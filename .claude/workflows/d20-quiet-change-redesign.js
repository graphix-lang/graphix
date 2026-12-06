export const meta = {
  name: 'd20-quiet-change-redesign',
  description: 'Rethink where quiet (fire-less) value changes come from and pick the rule that removes the D20 cascade',
  phases: [
    { title: 'Understand', detail: 'map wake catch-up, escape channels + D20 history, kernels' },
    { title: 'Design', detail: 'four independent candidate rules' },
    { title: 'Verify', detail: 'adversarial lenses per design: events, engines+implementation' },
    { title: 'Synthesize', detail: 'design doc + recommendation + draft ruling item' },
  ],
}

const COMMON = `
You are part of a design study for the Graphix language (repo /home/eric/proj/graphix, a reactive dataflow
language; CLAUDE.md is loaded for you and describes the semantics). Eric (the language's author) asked:
"Why would something update quietly anyway? Isn't an update a fire by definition?" We are re-examining the
design behind a chain of rulings (D20 and follow-ups 1-3) about "quiet changes".

THE SITUATION (verified by the coordinator):
- At the source every change is a fire. A "quiet change" is a value a reader sees change with no fire.
- It arises from two of Eric's rules interacting (design/wake_catchup.md, "The rule (Eric, 2026-09-01)"):
  (1) sleep is pause: an unselected select arm (also a paused collection slot, a call whose function value is
  bottom: callsite::Absent, collection::SourceSeen::Paused) stops updating and, at its wake, recomputes from
  the world as it stands, reading standing values STALE; (2) an event influences a select exactly once: one
  fire bit per tracked input per select, consumed by whichever arm/guard reads it, so a fire arm B consumed
  while arm A slept is not replayed to A at its wake (this is what keeps a modal from re-submitting the
  Enter that opened it). So at a wake the woken region's values (a let's republication, a formal re-seeded,
  a stale scrutinee's pattern binds, a module val relayed) take new values STALE.
- Inside the woken region that is harmless (every node there has a slept bit and recomputes). The trouble is
  a node that did NOT sleep reading such a value: e.g. a closure created in the arm and held outside.
  Probe ~/ptmp/cr29/scratch/r17-o1/bound-bind-policy/sf.gx (and sfp.gx, the same with \`x + 0\`):
      let g = select sel { 0 => mk(n), _ => mk(n + 100) };   // mk = |x: i64| |y: i64| { let z = y; x }
      let h = once(g);                                        // holds arm 0's closure, capturing formal x
      let a = clk ~ select k { 0 => h(1), _ => -1 };          // a reader that never sleeps
  arm 0 sleeps, n fires (consumed by arm 1), arm 0 wakes and re-seeds x to the present n with no fire: h's
  body sees x change quietly; a bare read showed the new value while \`x + 0\` rode the old one.
- The D20 cascade (all in ~/ptmp/cr-discuss.md; search "D20"): D20 (11-03) fuse every run-time bind
  (bound-bind-policy-01); D20 follow-up (11-05) ruled (a): a quiet change reaches every reader as a stale
  value, operators recompute on it (CR quiet-refresh-op-01 in graphix-compiler/src/node/mod.rs, run
  \`cr show quiet-refresh-op-01\`); follow-up 2 (11-09) ruled (3): a quiet change updates values in place,
  never structure (a select keeps its arm, a collection its length until a real fire) — chosen because
  option (1) "a node a refresh brings into being is resumed, not born" failed three review rounds
  (~/ptmp/cr29/scratch/review-r16/d20-r1-1 .. d20-r3-2: extra fires, lost events, a peek that ran calls);
  follow-up 3 (open): (3) is built in the node-walk (git branch r19-e-wip-quiet-refresh, 6443adef9; also
  r19-e-wip-bound-bind) but fused kernels cannot follow it without new per-select/per-collection state, and
  main already diverges between engines on k_later_nat.gx (38 fused vs 1008 node-walk at clk 9). Probes:
  ~/ptmp/cr29/scratch/r19/19e/*.gx (f_sel, f_lenarr, f_lenarr_nat, f_armconst, k_later, k_later_nat).
- The coordinator's hypothesis (to be tested, not assumed): the exactly-once rule is scoped to a select's
  own output, but values also leave an arm through captures/references; a rule "each READER sees each event
  once" (the wake delivers a refresh FIRED, once, to readers outside the woken region that missed the
  event; inside the select nothing changes) would make quiet changes vanish for awake readers and dissolve
  follow-ups 1-3. Existing machinery that may help: writes stamp their variable with the cycle
  (branch::standing_stamp, ExecCtx::deliver), each arm records the first cycle it missed
  (node::wake::ArmClock), catch-up scopes (node::wake::CatchUp) already deliver a fresh callee's missed
  inputs FIRED, TrackedFires::observe_late.

DOCS TO READ (as needed): design/wake_catchup.md (the rule, rejected alternatives, "Inputs learned as an arm
runs", "The value channel re-reaches the store"), design/organic_firing.md, design/dense_delivery.md,
design/walk_pruning.md, design/strict_fusion.md, design/activation_state.md, design/seq_blocks.md.

RULES FOR YOU:
- Read-only on the repos: never edit /home/eric/proj/graphix or /home/eric/proj/netidx, never commit,
  never check out branches there (read branches with \`git -C /home/eric/proj/graphix show/diff/log\`).
- Load the \`graphix-lang\` skill before reading or writing any Graphix program.
- You may run probes with main's debug binary (current main 3d73e2e1c):
  \`systemd-run --user --scope -q -p MemoryMax=6G -p MemorySwapMax=0 timeout -s KILL 60 ~/tmp/cr29/d20x/graphix --no-cache [--no-fusion] FILE\`
  (default is fused; --no-fusion is the node-walk; GRAPHIX_PAR=force forks). A probe must end itself:
  \`sys::exit(sys::time::after_idle(duration:300.ms, 0))\`. Write probe files under ~/tmp/cr29/d20x/<your label>/.
  Never run anything uncapped. No builds, no fleet, no cargo.
- Cite code as file:line. Be concrete: programs, observed outputs, predicted outputs.
`

const UNDERSTAND = [
  { key: 'wake', prompt: `${COMMON}
YOUR TASK (label: understand-wake): Map the wake catch-up machinery AS BUILT. Cover: how fire bits are set,
OR-accumulated and consumed (select.rs TrackedFires, observe/observe_late, deselect), ArmClock and CatchUp
scopes (node/wake.rs), how a woken arm/call/collection decides what is delivered FIRED vs STALE, every place
a quiet (standing, fire-less) delivery is produced (Bind republication at wake, CallSite refreshing arg ids,
GXLambda re-seeding formals, MapQ, module vals, stale scrutinee binds, trait defaults relayed...), the
store's write stamps (standing_stamp) and how a reader could learn "this binding was written since cycle C".
Then list the pins (test names, file) that encode exactly-once / no-phantom (the modal Enter etc.) and
what each asserts. End with: what minimal information would be needed, at a wake, to deliver a refresh
FIRED to exactly the readers outside the woken region that missed the event, and whether it exists today.
Return a structured markdown report (under 1800 words) with file:line citations.` },
  { key: 'escape', prompt: `${COMMON}
YOUR TASK (label: understand-escape): Enumerate EVERY channel by which a value produced or re-seeded inside a
sleepable region (select arm, paused collection slot, Absent call instance, seq machine step) can be read
by a node that does not sleep with it: held closures/captures (once(g), a function value stored in a let or
a <- target), references (&, &mut, places, moving references), module vals, <- connect targets written from
the arm, collection results, dynamic modules, anything else. For each channel: write a small probe, run it
on main (node-walk and fused, and GRAPHIX_PAR=force where relevant), and report whether a reader outside
sees a quiet change today (value changes, no fire) and what it shows. Also summarize the D20 history
precisely: what of follow-up 1 (a) is on main (find the commits: git log --grep quiet, --grep D20,
--grep refresh), what the two WIP branches change (git diff main...r19-e-wip-quiet-refresh --stat and the
key hunks; same for r19-e-wip-bound-bind), and what each of the three failed review rounds of option (1)
found (read ~/ptmp/cr29/scratch/review-r16/d20-r*/ — notes, logs, probes). Return a structured markdown
report (under 2000 words): a table of channels (channel, probe path, node-walk result, fused result,
quiet today?), then the D20 history.` },
  { key: 'kernels', prompt: `${COMMON}
YOUR TASK (label: understand-kernels): Map how fused kernels (graphix-compiler/src/fusion/, design/strict_fusion.md,
design/distributed_jit.md, design/dense_delivery.md kernel parts) treat standing/stale vs fired inputs: the
stale masks and slept bit, how a fused select routes (by value every run?), how a fused collection decides
resize and fires (SlotFlags::exact_stale, prev-length words), what persistent state a kernel holds across
runs, how a run-time bind's instance is fused (fusion::fuse_instance) and how its captures reach the kernel.
Reproduce the engine divergence on k_later_nat.gx (run node-walk vs fused on main) and explain its cause in
the code. Then assess, for each candidate semantics, what kernels would need: (i) a wake delivers a refresh
FIRED, once, to readers outside the woken region (so kernels downstream only ever see fired changes);
(ii) the current ruling (3): a quiet change never re-routes/resizes (kernel state per select and collection);
(iii) option (1): structure follows the value, entries resumed not born. Return a structured markdown report
(under 1800 words) with file:line citations and a cost estimate per option.` },
]

const DESIGNS = [
  { key: 'A-per-reader-once', prompt: `DESIGN A, "each reader sees each event once": the exactly-once rule is restated per reader instead of
per select output. A wake delivers to readers OUTSIDE the woken region (who never saw it) each event they
missed, FIRED, once; inside the select (its arms, guards, output) the existing consumption rule is unchanged,
so the modal Enter is still never re-raised there. Quiet changes then never reach an awake reader. Work out
the precise rule, how "outside the woken region" and "missed" are decided (stamps, ArmClock, boundaries,
readers' registration), what happens to D20 follow-up 1 (a) and follow-up 2 (3) (can they be retired?), and
whether any channel (references, module vals, collections, seq) breaks the "never quiet" claim.` },
  { key: 'B-structure-follows-value', prompt: `DESIGN B, "structure follows value" (option (1) revisited): quiet changes stay as they are (stale,
no fire), but a quiet change re-routes a select and resizes a collection like any value change, and a node
it brings into being is RESUMED, not born (constants stand, first read is no fire). It failed three review
rounds in the node-walk (read why, ~/ptmp/cr29/scratch/review-r16/d20-r*). Find a formulation that avoids
those failures (e.g. a dedicated View, or reusing the wake view for a refresh-entered arm), and say whether
kernels need anything (they already route by value).` },
  { key: 'C-status-quo-3', prompt: `DESIGN C, "the current path": keep ruling (3) (a quiet change updates values in place, never structure)
and finish it in the kernels as follow-up 3's rec (a) proposes: a state word per fused select for its kept
arm (at the root, per loop slot, per callee site, cleared when the select is not reached), a length cap per
fused collection, and answers to (i) the refreshed value no longer fits the kept arm, (ii) a stale source
shrinks, (iii) whether a fire of the kept arm's own input re-routes. Make the strongest honest case for it,
cost it precisely, and state what stays semantically awkward (the lag of routing behind values).` },
  { key: 'D-escapes-sleep-with-region', prompt: `DESIGN D, "escaped readers belong to their region": instead of changing delivery, treat a reader that
reads a value through a channel rooted in a sleepable region (a held closure's captures, a reference into
the region, ...) as part of that region for catch-up purposes: when the region wakes, such readers are
caught up by the region's own wake rule (they get the region's tracked fires, consumed per the select), or
they read the value as of the region's sleep until the region's output fires. Work out which variant is
coherent, what it means for a closure called while its creating arm sleeps, and whether it removes the
D20 cascade.` },
]

const DESIGN_SCHEMA = {
  type: 'object',
  properties: {
    name: { type: 'string' },
    rule: { type: 'string', description: 'the language-level rule, one paragraph, as it would read in CLAUDE.md' },
    rationale: { type: 'string' },
    scenarios: { type: 'array', items: { type: 'object', properties: {
      program: { type: 'string', description: 'probe path or inline program' },
      today: { type: 'string' }, under_design: { type: 'string' } }, required: ['program', 'under_design'] } },
    retires: { type: 'string', description: 'which rulings, CRs, branches and pins it retires or changes' },
    implementation: { type: 'string', description: 'sketch with file:line, node-walk and kernels' },
    cost: { type: 'string', description: 'build effort, hot-path cost, risk' },
    risks: { type: 'array', items: { type: 'string' } },
    open_questions: { type: 'array', items: { type: 'string' } },
  },
  required: ['name', 'rule', 'rationale', 'scenarios', 'retires', 'implementation', 'cost', 'risks'],
}

const VERDICT_SCHEMA = {
  type: 'object',
  properties: {
    design: { type: 'string' },
    lens: { type: 'string' },
    verdict: { type: 'string', enum: ['holds', 'fixable', 'broken'] },
    breaks: { type: 'array', items: { type: 'object', properties: {
      program: { type: 'string' }, today: { type: 'string' }, under_design: { type: 'string' },
      why_wrong: { type: 'string' }, severity: { type: 'string', enum: ['fatal', 'serious', 'minor'] },
      fix: { type: 'string' } }, required: ['program', 'under_design', 'why_wrong', 'severity'] } },
    notes: { type: 'string' },
  },
  required: ['design', 'lens', 'verdict', 'breaks', 'notes'],
}

const LENSES = [
  { key: 'events', prompt: `LENS: events. Try to make the design raise a PHANTOM event (an event a consumer reacts to twice, or
one re-raised to a consumer that already acted on it: a <- write, a ~ sample, a seq trigger, a queue, an
effect call) or LOSE an event (one some consumer should have seen once and never does), or show a value a
reader sees that no serial history of fires could produce. Use modal-style programs (an arm opened by an
event that must not re-submit it), the wake_catchup pins (lang::select::*, lib_tests/callable.rs, findings
dirs named in design/wake_catchup.md), held closures, references, nested selects, collections, seq steps.
Run today's behavior on main for each program and state precisely what the design would produce.` },
  { key: 'engines-impl', prompt: `LENS: engines and implementation. Find programs where the node-walk and a fused kernel implementing the
design must disagree, or where the rule needs information the node graph does not have at the point it is
needed; check parallel evaluation (forked branches merging), walk pruning (a skipped boundary that the
rule needs to visit), images/warm starts, run-time binds (bound-bind-policy-01), and the hot-path cost
(does every delivery or every cycle pay?). Check the design's implementation sketch against the code it
cites (file:line) and say what is wrong or missing.` },
]

phase('Understand')
const maps = await parallel(UNDERSTAND.map(u => () =>
  agent(u.prompt, { label: `understand:${u.key}`, phase: 'Understand' })))
const mapText = UNDERSTAND.map((u, i) => `===== MAP: ${u.key} =====\n${maps[i] ?? '(missing: this reader failed)'}`).join('\n\n')
log(`maps: ${maps.filter(Boolean).length}/${UNDERSTAND.length}`)

const results = await pipeline(
  DESIGNS,
  d => agent(`${COMMON}\n\nThe study's maps of the code (from three readers):\n\n${mapText}\n\n` +
    `YOUR TASK (label: design:${d.key}): ${d.prompt}\n\nBe concrete and honest: run probes where they settle a ` +
    `question; give for each scenario (at least sf.gx/sfp.gx, f_sel.gx, f_lenarr.gx, k_later_nat.gx, a modal ` +
    `Enter program, one reference channel, one collection) what happens today and under your design. A design ` +
    `that does not work must say so. Return the structured result.`,
    { label: `design:${d.key}`, phase: 'Design', schema: DESIGN_SCHEMA }),
  (design, d) => design === null ? null : parallel(LENSES.map(l => () =>
    agent(`${COMMON}\n\nThe study's maps of the code:\n\n${mapText}\n\nTHE DESIGN UNDER REVIEW (${d.key}):\n` +
      `${JSON.stringify(design, null, 2)}\n\nYOUR TASK (label: verify:${d.key}:${l.key}): you are an adversarial ` +
      `reviewer; assume the design is wrong until you have checked it. ${l.prompt}\nVerdict: holds (no break you ` +
      `could find), fixable (breaks with a local fix you give), broken (a fatal break). Return the structured result.`,
      { label: `verify:${d.key}:${l.key}`, phase: 'Verify', schema: VERDICT_SCHEMA })))
    .then(vs => ({ key: d.key, design, verdicts: vs.filter(Boolean) })),
)

const done = results.filter(Boolean)
log(`designs reviewed: ${done.length}/${DESIGNS.length}`)

phase('Synthesize')
const report = await agent(`${COMMON}\n\nThe study's maps:\n\n${mapText}\n\nTHE DESIGNS AND THEIR ADVERSARIAL REVIEWS:\n` +
  `${JSON.stringify(done, null, 2)}\n\nYOUR TASK (label: synthesize): write the design study to ` +
  `/home/eric/ptmp/cr29/d20x/d20-redesign.md (create it; ~/ptmp is persistent). Audience: Eric, who reviews ` +
  `rather than writes code; be concise, plain words, file:line references, no jargon he would have to decode. ` +
  `Sections: 1. The answer to his question (where quiet changes come from, in a paragraph, with the sf.gx ` +
  `example). 2. The channels by which a woken region's values reach awake readers (table). 3. Each design: the ` +
  `rule, what it retires, cost, and the reviewers' verdicts with the breaks that survived (do not hide a fatal ` +
  `break; check the reviewers' claims against each other and the maps, and say where they disagree). ` +
  `4. A recommendation with its reasoning, and what it would undo of D20 follow-ups 1-3 and the two WIP ` +
  `branches. 5. A draft replacement for the Open item "D20 follow-up 3" in ~/ptmp/cr-discuss.md in that ` +
  `file's style (problem with the probe's observable, options with cost and risk, a rec, an empty ` +
  `"- **Answer:**" line) — write it only into the design doc, do NOT edit cr-discuss.md. 6. What a build would ` +
  `involve (steps, pins, the soak). Keep the doc under 2500 words. Return a 200-word summary of the ` +
  `recommendation and the doc path.`, { label: 'synthesize', phase: 'Synthesize' })

return { report, designs: done.map(d => ({ key: d.key, verdicts: d.verdicts.map(v => `${v.lens}: ${v.verdict} (${v.breaks.length} breaks)`) })) }
