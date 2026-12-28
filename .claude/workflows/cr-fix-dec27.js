export const meta = {
  name: 'cr-fix-dec27',
  description: 'Fix the 45 CRs picked for before 1.0: eight lanes (six Opus, two Sonnet, high effort), a fixer then one or two reviewers per CR, each lane gated and landed on fix27-staging',
  phases: [
    { title: 'Fix', detail: 'one fixer per CR, in lane order' },
    { title: 'Review', detail: 'one or two independent reviewers per CR; they correct or revert' },
    { title: 'Finish', detail: 'gate each lane and land it on fix27-staging' },
  ],
}

const LANES = [
 {
  "lane": "a",
  "model": "opus",
  "theme": "how the check simplifies a definition's type before it is generalized (typ/bounds/generalize.rs): two soundness bugs, then the function they live in",
  "items": [
   {
    "id": "rev1228-36",
    "sev": "bug/critical",
    "lenses": [
     "Two reviewers: this one takes soundness. Generate a few hundred random programs around the changed rule (untyped helpers, selects, wrappers, repeated calls, instances at different types), check, build and run them on bx quick, 02006be5a, b30e3195f and the lane's build, in both engines, and explain every difference.",
     "This one takes everything else: the repros of the CRs the fix or its note names, the rev1227-* repros in the repro directory that touch the same code, the cost (checkcost both forms, and the CR's own measurement), the tests (each fails without the fix), size, docs."
    ],
    "ctx": "The oldest of the four critical ones: every build so far has it. A review generator found it in 29 of 1,700 random programs built from chains of `let w = |x| or0([or0(x)])`-like helpers; write one like it and bring the count to 0. Compare what --check gives with what the build and the run give, since the second probe is a build refusal."
   },
   {
    "id": "rev1228-20",
    "sev": "bug/critical",
    "lenses": [
     "Two reviewers: this one takes soundness. Generate a few hundred random programs around the changed rule (untyped helpers, selects, wrappers, repeated calls, instances at different types), check, build and run them on bx quick, 02006be5a, b30e3195f and the lane's build, in both engines, and explain every difference.",
     "This one takes everything else: the repros of the CRs the fix or its note names, the rev1227-* repros in the repro directory that touch the same code, the cost (checkcost both forms, and the CR's own measurement), the tests (each fails without the fix), size, docs."
    ],
    "ctx": "Found with a switch in every pass of `contract_passthrough`: passes 2 and 5 each cause it alone, and it needs both off to go away; dropping duplicate `Use::Routed` is not the step. Make the correct rule first and pin it, even if it costs contraction in some shape; the next item restructures the function and the one after it takes the cost. The rev1227-25 repros and tests must stay fast (count work)."
   },
   {
    "id": "rev1228-35",
    "sev": "structure/medium",
    "lenses": [
     "Two reviewers: this one takes soundness. Generate a few hundred random programs around the changed rule (untyped helpers, selects, wrappers, repeated calls, instances at different types), check, build and run them on bx quick, 02006be5a, b30e3195f and the lane's build, in both engines, and explain every difference.",
     "This one takes everything else: the repros of the CRs the fix or its note names, the rev1227-* repros in the repro directory that touch the same code, the cost (checkcost both forms, and the CR's own measurement), the tests (each fails without the fix), size, docs."
    ],
    "ctx": "The coordinator's recommendation to Eric, which he accepted: replace much of this function by the simpler idea of (rev1227-25), that two calls of one scheme with the same argument cells inside one closing definition share one instance. Read (rev1228-37) before you start: it asks for that rule, and it is the next item, so if building the sharing here lets passes go, delete them here and say so on (rev1228-37). The function was 372 lines on b30e3195f and is 3,541 now; success is a file that is much shorter, each remaining pass a method with a test that fails without it, and the condition for merging two cells written once. No verdict may change (census 0/0 against the lane's build before you began, and the generators of the two items before you). If the sharing turns out unsound or slower, do the restructure alone and report why."
   },
   {
    "id": "rev1228-37",
    "sev": "perf/medium",
    "ctx": "Take what the item before you left. The probe script takes a binary; use quick builds, and pin the result by counting work. Targets: 12 layers at or below what 02006be5a cost for every leaf in the CR, and 2,000 field reads of one parameter not quadratic."
   }
  ]
 },
 {
  "lane": "b",
  "model": "opus",
  "theme": "relating unions with open members, functional updates, optional `&mut`, and what pack and db read back",
  "items": [
   {
    "id": "rev1228-19",
    "sev": "bug/critical",
    "lenses": [
     "Two reviewers: this one takes soundness. Generate a few hundred random programs around the changed rule (untyped helpers, selects, wrappers, repeated calls, instances at different types), check, build and run them on bx quick, 02006be5a, b30e3195f and the lane's build, in both engines, and explain every difference.",
     "This one takes everything else: the repros of the CRs the fix or its note names, the rev1227-* repros in the repro directory that touch the same code, the cost (checkcost both forms, and the CR's own measurement), the tests (each fails without the fix), size, docs."
    ],
    "ctx": "The fix of (rev1227-16) caused this. Putting the old condition back makes these four right and refuses the rev1227-16 repro again, so that is not the fix: the strip needs its union another way. All of these must hold at once: the four probes, the rev1227-16 and rev1227-15 repros, and the t-bounds-fix-03 probe (t-bounds-fix-strip-fixes-inside.sh). While you are there, that last CR only waits for tests of its probe's lines 1 and 4: add them and delete it."
   },
   {
    "id": "rev1228-38",
    "sev": "bug/high",
    "ctx": "`strip_head_cells` is the precedent the CR names. (rev1228-24), an optional `&mut` unwrapped by a select, is a neighbour in the same code and is not on the list: fix it too only if your rule covers it with no more code, and then X it as well."
   },
   {
    "id": "rev1228-39",
    "sev": "bug/high",
    "ctx": "A silent run-time failure one wrapper away from a fixed one: try two wrappers, a wrapper with a third parameter, a wrapper made by a function, and str::parse, a cast and pack::read in place of json::read."
   },
   {
    "id": "rev1228-21",
    "sev": "bug/high",
    "ctx": "The count is what matters: try 2 to 40 records and 1 to 5 updates in a row, over a select, an array of literals and a parameter. The two existing tests the CR names pin the wrong rule (arrivals): change them to the number of distinct records and say so. The cost repro of t-bounds-mod-01 (`{st with f: v}` doubling) must stay flat."
   },
   {
    "id": "rev1228-15",
    "sev": "bug/high",
    "lenses": [
     "Two reviewers: this one takes soundness. Generate a few hundred random programs around the changed rule (untyped helpers, selects, wrappers, repeated calls, instances at different types), check, build and run them on bx quick, 02006be5a, b30e3195f and the lane's build, in both engines, and explain every difference.",
     "This one takes everything else: the repros of the CRs the fix or its note names, the rev1227-* repros in the repro directory that touch the same code, the cost (checkcost both forms, and the CR's own measurement), the tests (each fails without the fix), size, docs."
    ],
    "ctx": "For `CastInput::Marked` only. Lane g changes how unmarked data ranks the members (t-cast-03, t-cast-04) in the same two files at the same time: keep the two paths apart so the landing merges. D96 (~/ptmp/cr-discuss.md) rules which unions `PackData` refuses; do not widen what it refuses. If `check_wire_pair` can then shrink as the CR says, shrink it, with a generator that writes and reads back random values of random unions. The stored format does not change."
   },
   {
    "id": "rev1228-16",
    "sev": "perf/medium",
    "ctx": "A trial is in design/review-2026-12-26/repro/rev1228-trial-fixes.diff (the textdata.rs part): it keeps a result that rests on an open type until the outermost type closes, and leaves out `wire_meet`'s pairs. Check that rule for soundness before you take it (a result that leans on an open type is only good if the outermost one ends the way it assumed); `matches.rs` with `Rests` is the pattern. Take it after the item before you, on what that left of the walk."
   }
  ]
 },
 {
  "lane": "c",
  "model": "opus",
  "theme": "the caught-up mark every tag carries, and what `await`, `live` and a new run of a `seq` make of it",
  "items": [
   {
    "id": "rev1228-28",
    "sev": "perf/high",
    "lenses": [
     "Two reviewers: this one takes the meaning. The mark decides what `await` ignores: run every `seq`, `await`, `on` and wake fixture in all four modes, with GRAPHIX_PAR=force, GRAPHIX_PRUNE=audit and from a warm image, and write programs whose answer depends on the mark through every operator that joins two tags, native and interpreted.",
     "This one takes the cost and the rest: the CR's two probes in instructions on quick builds against 02006be5a, map and plain recursion too, kernel sizes, the test depth put back to 25, the docs that describe the tag."
    ],
    "ctx": "First in the lane because the next two change what the bit means: settle its representation here. The CR says how: store it as \"not genuine\", set whenever STALE is, so a join is one AND. Target: within a few percent of 02006be5a on both probes. Put the depth of `twin_mode_fuses_nested_pure_shapes` back to 25. An image or a value on disk never holds a tag, but check that before you rely on it. Kernels will change: bless the fusecheck manifest once, after reading it."
   },
   {
    "id": "rev1228-26",
    "sev": "bug/high",
    "ctx": "The neutral mark the CR proposes has to fit the representation the item before you chose. Try constants made in a step, in a `fresh` block, by a default, by a literal list, by `sys::args()`, under a callee two calls deep, and joined with a genuine and with a caught-up input. The rev1227-31 repros must stay right."
   },
   {
    "id": "rev1228-27",
    "sev": "bug/medium",
    "ctx": "Find every builtin that makes its own tag (the CR names the constructor) and decide each: one whose output answers an input takes that input's mark, one that makes an event of its own is genuine. A plain `t <- rep` drops the mark by design: a write is an event. Say that rule in seq.md, the skill's seq.md and design/seq_blocks.md, with a tested example, and do not change it."
   },
   {
    "id": "rev1228-25",
    "sev": "bug/high",
    "ctx": "The per-arm sets came with (rev1227-34): its repro and `rev1227_34_live_level_after_other_arm` must stay right. Test with an event and at least three runs, two and three arms, guards, and an arm that slept through several runs."
   },
   {
    "id": "x-engine-seq-errors-03",
    "sev": "bug/medium",
    "ctx": "Checked today: it still happens on this tree, the probe prints ((1, 160), (1, 60)). Same bookkeeping as the item before you."
   }
  ]
 },
 {
  "lane": "d",
  "model": "opus",
  "theme": "recursion: when a call is a re-entry, what a deferred collection is resolved under, and what building a recursion costs",
  "items": [
   {
    "id": "rev1228-29",
    "sev": "bug/critical",
    "lenses": [
     "Two reviewers: this one takes the meaning. Trees, lists and mutual recursions whose levels close and reopen, grow and shrink, with state in the body, collection callbacks and closures over an argument: both engines, forked, pruned, and against 02006be5a and b30e3195f. Every value pinned must be right, not only finite.",
     "This one takes cost and memory: build time and instructions of every probe of (rev1228-30), (rev1228-31), (rev1227-29), (rev1227-35) and (rev1227-36), memory over many reopenings (does it level off?), the image, the tests."
    ],
    "ctx": "It takes 8 GB in 40 s: run it only through the tools. --no-fusion is right, so the interpreter is the answer key for the values. An earlier trial for (rev1227-29) broke `seq_steps::a_callback_born_with_its_step_fires_nothing` in the interpreter only: run the language tests in all modes."
   },
   {
    "id": "rev1228-31",
    "sev": "perf/high",
    "ctx": "8 was the coordinator's number, from a trial that did not try hand-written nests; do not look for another number. The CR's rule: a nest of distinct written calls cannot outgrow its text, so count only re-entries through the same written call. The item before you and the one after you use the same stack: keep one notion of re-entry."
   },
   {
    "id": "rev1228-30",
    "sev": "perf/high",
    "ctx": "An interpreter or a document editor with a helper per arm is ordinary code. Target: the probe at or below 02006be5a's time, and flat as helpers are added up to ten. Pin the number of instances built, not the time."
   },
   {
    "id": "rev1228-33",
    "sev": "bug/medium",
    "ctx": "Silent wrong state. Two probes; the second is an older neighbour in `check_active_call_reentry`. Try an alias of an alias, a field, a parameter, a select between two functions."
   },
   {
    "id": "rev1228-32",
    "sev": "perf/medium",
    "ctx": "2,000 events over 10,000 rows is a table in a UI. Decide it from the argument types where they can hold no function; that must cost nothing per event."
   }
  ]
 },
 {
  "lane": "e",
  "model": "opus",
  "theme": "what an impl of Eq, Ord, Display or Cast may do, and when it may run",
  "items": [
   {
    "id": "rev1228-08",
    "sev": "bug/high",
    "lenses": [
     "Two reviewers: this one takes soundness. Generate a few hundred random programs around the changed rule (generic abstract types, their Eq, Ord and Display impls, sorts, map keys, mixed instances in one collection), check, build and run them on bx quick, 02006be5a, b30e3195f and the lane's build, in both engines, and explain every difference.",
     "This one takes everything else: the repros of the CRs the fix or its note names, the rev1227-* repros in the repro directory that touch the same code, the cost (checkcost both forms, and the CR's own measurement), the tests (each fails without the fix), size, docs."
    ],
    "ctx": "Eric ruled D103 (a) today: see the CR's note and the item in ~/ptmp/cr-discuss.md. Build that: `Ord::cmp` and `Eq::eq` take a union, the second check at a union goes, about 300 lines of it. Six tests change, the five `d100_*_refused` and `variadic_trait_param_is_one_type`; no others should. `Display::fmt` and `Cast` stay as they are: keep a refusal for them where the check needs one. Update design/traits.md, the book's udt/traits.md and the skill's modules.md."
   },
   {
    "id": "rev1228-09",
    "sev": "bug/high",
    "ctx": "After the item before you. Both halves: an ordinary trait call refused, and an impure one let through. The refusal, where there is one, belongs to --check and not to the build."
   },
   {
    "id": "rev1228-13",
    "sev": "bug/medium",
    "ctx": "Eric ruled D102 (a) today: see the CR's note and the item in ~/ptmp/cr-discuss.md. One small function that says whether a statement only builds values. Text only: it follows no call. The refusal names the `let` and what to do."
   },
   {
    "id": "rev1228-11",
    "sev": "bug/medium",
    "ctx": "With D102 built, see what is left of it."
   },
   {
    "id": "rev1228-12",
    "sev": "bug/medium",
    "ctx": "An impl counts as standing at the first mention of its trait or its target. Still text only."
   },
   {
    "id": "rev1228-10",
    "sev": "perf/medium",
    "ctx": "The trial in design/review-2026-12-26/repro/rev1228-trial-fixes.diff is one deleted line in coretraits.rs. Check why it is sound (the CR says), give `is_monomorphic_concrete` the same, and pin steps."
   }
  ]
 },
 {
  "lane": "f",
  "model": "opus",
  "theme": "`*r` in an `on` block, and what a `use` installs",
  "items": [
   {
    "id": "rev1228-01",
    "sev": "bug/high",
    "lenses": [
     "Two reviewers: this one takes the meaning. Every shape of a deref in an `on` block (a parameter, a capture, a callback's row, a helper's helper, a nested block, an arm that slept, `&mut`), at every event: when it answers and with which value, both engines, forked, pruned, warm image, against the rule in design/on_blocks.md.",
     "This one takes everything else: the repros of the CRs the fix or its note names, the rev1227-* repros in the repro directory that touch the same code, the cost (checkcost both forms, and the CR's own measurement), the tests (each fails without the fix), size, docs."
    ],
    "ctx": "A trial is in design/review-2026-12-26/repro/rev1228-trial-fixes.diff (place.rs, lambda/instance.rs, expr/seq/on.rs). It is right on both probes; it changes `rev1227_32_on_callback_late_rows_and_arms` and the unit test `on_block_and_lambda_derefs_mark_uniformly_in_place`, which the next item settles: read (rev1228-03) first. It has no image record for the second clock: the codec writes only one of the two ids."
   },
   {
    "id": "rev1228-03",
    "sev": "bug/medium",
    "ctx": "The coordinator's view: design/on_blocks.md rule 1 is the rule (\"the value the last event took\"), and the answer must not depend on whether the arm was awake at the event. Change the two pins to it. If the sample cannot be had where the reference is bound without a new mechanism, stop and report: the other choice (say in the rule that this case is live) is Eric's."
   },
   {
    "id": "rev1228-02",
    "sev": "bug/high",
    "ctx": "Pruning must never change an answer: `GRAPHIX_PRUNE=audit` is the check. The first item of the lane hides this probe, so test a callee that calls the callback on events of its own."
   },
   {
    "id": "rev1228-05",
    "sev": "bug/high",
    "lenses": [
     "Two reviewers: this one takes the meaning: random blocks of `use`, globs, `mod` and shadowing in functions, instances, callbacks, seq steps and dynamic modules; the check and the run must read the same binding every time, in both engines and from a warm image.",
     "This one takes everything else: the repros of the CRs the fix or its note names, the rev1227-* repros in the repro directory that touch the same code, the cost (checkcost both forms, and the CR's own measurement), the tests (each fails without the fix), size, docs."
    ],
    "ctx": "A SIGSEGV. A trial is in design/review-2026-12-26/repro/rev1228-trial-fixes.diff (uses.rs, env/lexical.rs): right in all six shapes, but it leaves the record out of the image, so a warm start could still fail. A simpler rule is welcome."
   },
   {
    "id": "x-scoping-01",
    "sev": "bug/medium",
    "ctx": "Checked today: the direct import is right now, `use ui::*; use list::len` still takes the package's `len`."
   },
   {
    "id": "x-scoping-05",
    "sev": "bug/medium",
    "ctx": "Checked today: still (5, \"a::sub\"). Declarations are in force throughout their list, whatever their order."
   }
  ]
 },
 {
  "lane": "g",
  "model": "sonnet",
  "theme": "casts of unmarked data, dead arms that pass, a name declared twice, and tests that hold nothing",
  "items": [
   {
    "id": "t-cast-01",
    "sev": "bug/medium",
    "ctx": "Both engines share this code, so only exact values catch it. The CR names three more places that drop a source type they have."
   },
   {
    "id": "t-cast-03",
    "sev": "bug/medium",
    "ctx": "Unmarked data only. Lane b changes how marked data (pack, db) picks a member in the same files (rev1228-15): keep the two paths apart. A published \"007\" must not come back as 7."
   },
   {
    "id": "t-cast-04",
    "sev": "bug/medium",
    "ctx": "Unmarked data only, as the item before you. Write a generator that publishes random values of random unions and reads them back, and say in design/distinct_composite_forms.md and the skill's data.md what order the members are tried in."
   },
   {
    "id": "x-typecheck-patterns-02",
    "sev": "bug/medium",
    "ctx": "This refuses programs that pass today: census first. If the stdlib, the book or netidx has such an arm, it is dead there too: remove the arm where that is plainly right and list it, stop if it is not."
   },
   {
    "id": "x-typecheck-bounds-03",
    "sev": "bug/medium",
    "ctx": "The harder of the two. A returned `&mut st` must stay accepted. Census. If it needs more than a local rule, report PARTIAL with what you found rather than build a new pass; lane a is reworking generalize.rs at the same time, so do not touch that file."
   },
   {
    "id": "t-env-a-05",
    "sev": "bug/medium",
    "ctx": "Checked today: a trait used before its declaration is refused with another message; the module half is as the CR says. The two repos must not need a change (census)."
   },
   {
    "id": "rev1228-34",
    "sev": "test-gap/medium",
    "ctx": "Tests only: change no code outside tests. For each test the CR names, make it fail on the tree that has the bug (`bx 02006be5a` or `b30e3195f` tells you whether the program shows it), or rename it to say it is a control. Replace the asserts on seconds by counts of work. Do it last: other lanes change some of these; leave `rev1227_32_*` to lane f and the `d100_*_refused` ones to lane e."
   }
  ]
 },
 {
  "lane": "h",
  "model": "sonnet",
  "theme": "calls, lets, imports and methods that mean something else than they say",
  "items": [
   {
    "id": "c-callsite-02",
    "sev": "bug/medium",
    "ctx": "Checked today: still hangs, with no message. `deliver_owed` over the default node's refs before its first update, as the dispatch below does."
   },
   {
    "id": "x-seq-sampling-03",
    "sev": "bug/medium",
    "ctx": "Checked today: still (5, 0). The three documents the CR names state the ruling without this exception."
   },
   {
    "id": "x-scoping-07",
    "sev": "bug/medium",
    "ctx": "Checked today: still reads live. Lane f changes `*r` in on.rs at the same time; your change is the redirect in rewrite.rs. A `use` of a function, a type or a module in a lambda stays as it is."
   },
   {
    "id": "x-sleep-wake-02",
    "sev": "bug/medium",
    "ctx": "Checked today: `on 7`, `seqq 7` and `seqq let k = 7` still run when their arm is entered. The lowering marks the lets it makes for the machine; nothing is recognized by its `#`. No other birth rule is added (design/bind_driven_bodies.md)."
   },
   {
    "id": "x-rerun-3-02",
    "sev": "bug/medium",
    "ctx": "Checked today: prints \"bad\". All of the destructured forms the CR names: `let mut`, `&mut a`, and the annotated lets of `seq`, `seqq`, `on` and `fresh`. Census."
   },
   {
    "id": "c-traits-02",
    "sev": "bug/medium",
    "ctx": "Checked today: two of the three pairs are refused in one order and accepted in the other. A bare method name dispatches, as in a trait's default bodies. The runtime-only method case is yours to decide: refuse it in both orders, naming what to write. Lane e deletes code in the same file; stay in how the methods are bound. Census."
   }
  ]
 }
]

const OUT = {
  type: 'object',
  properties: { status: { type: 'string' }, commit: { type: 'string' }, report: { type: 'string' } },
  required: ['status', 'commit', 'report'],
}
const head = (role, L) =>
  `Read /home/eric/ptmp/fix27/brief.md first and follow it. Your role: ${role}. Your lane: ${L} (worktree /home/eric/proj/graphix-lanes/${L}, branch fix27-${L}). cd there before anything else.`
const say = r => (r ? `status ${r.status}, commit ${r.commit}\n${r.report}` : null)
const DIED = 'The agent before you died without a report. Look at git status and git log in the worktree: uncommitted changes belong to it. Judge whether they are a usable fix (finish it, test it, commit it and X the CR as it would have) or take them out, reverting only the files it touched for this CR. If there is no fix at all, make it: you are then the fixer, status CORRECTED.'
const st = r => (r ? r.status : 'DIED')

async function runLane(lane) {
  const L = lane.lane
  const m = { model: lane.model, effort: 'high' }
  const results = []
  for (const it of lane.items) {
    const ctx = `\n\nWhat the coordinator adds (a guide, not a ruling; the code wins):\n${it.ctx}`
    const done = results.map(r => `- ${r.id}: fixer ${st(r.fixer)} / reviewer ${r.reviewers.map(st).join(', ')}`).join('\n')
    const before = done ? `\n\nEarlier in this lane (their commits are under yours; their entries are in ~/ptmp/fix27/log.md):\n${done}` : ''
    const serious = it.sev.includes('critical') || it.sev.includes('high')
    let fix = null, reviewers = [], again = ''
    for (let round = 1; round <= (serious ? 2 : 1); round++) {
      const tag = round > 1 ? ':again' : ''
      fix = await agent(
`${head('FIXER', L)} The lane's theme: ${lane.theme}.

Your CR: ${it.id} (${it.sev}). Read it with \`hx cr show ${it.id}\`.${ctx}${again}${before}

The other CRs of your lane belong to agents before or after you: do not fix them, but you may note what you learn on one with \`hx cr note <id> --as claude\`.`,
        { label: `fix:${L}:${it.id}${tag}`, phase: 'Fix', schema: OUT, ...m })
      reviewers = []
      let prior = ''
      const lenses = it.lenses || ['']
      for (let i = 0; i < lenses.length; i++) {
        const last = i === lenses.length - 1
        const lens = lenses[i] ? `\n\nYour part of this review: ${lenses[i]}${last ? '' : ' Another reviewer follows you, so when the fix holds leave the XCR in place (status ACCEPTED); that one deletes it.'}` : ''
        const rev = await agent(
`${head('REVIEWER', L)} The lane's theme: ${lane.theme}.

The CR under review: ${it.id} (${it.sev}).${ctx}${lens}

The fixer's report:

${say(fix) || DIED}${prior}${before}`,
          { label: `review:${L}:${it.id}${lenses.length > 1 ? ':' + (i + 1) : ''}${tag}`, phase: 'Review', schema: OUT, ...m })
        reviewers.push(rev)
        prior += `\n\nThe reviewer before you (its commits are in the worktree; check again what it changed):\n\n${say(rev) || 'It died without a report: see git status and git log for what it left.'}`
        if (rev && rev.status.startsWith('REVERTED')) break
      }
      const lastRev = reviewers[reviewers.length - 1]
      if (!(lastRev && lastRev.status.startsWith('REVERTED'))) break
      again = `\n\nA first fix was made and taken out again. Start from what was learned. The first fixer's report:\n\n${say(fix) || 'none'}\n\nThe reviewer who reverted it:\n\n${say(lastRev)}`
    }
    results.push({ id: it.id, fixer: fix, reviewers })
    log(`${L} ${it.id}: fixer ${st(fix)}, review ${reviewers.map(st).join(', ')}`)
  }
  const summary = results.map(r => `- ${r.id}: fixer ${st(r.fixer)}, reviewer ${r.reviewers.map(st).join(', ')}`).join('\n')
  const fin = await agent(
`${head('FINISHER', L)} The lane's theme: ${lane.theme}.

Your lane's CRs and their outcomes:
${summary}

In your report, list: every CR of the lane that is still in your tree at your tip and why (\`hx cr list\`, against the list above); every new CR the lane wrote; every pin, budget or limit the lane changed; what the census says is newly refused or newly accepted; every annotation or edit the lane made to the stdlib, the book's examples or a \`.gx\` file; and what you would have the next reviewer look at first.`,
    { label: `finish:${L}`, phase: 'Finish', schema: OUT, ...m })
  log(`${L} finished: ${st(fin)}`)
  return { lane: L, results, finisher: fin }
}

return await parallel(LANES.map(lane => () => runLane(lane)))
