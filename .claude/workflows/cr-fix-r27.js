export const meta = {
  name: 'cr-fix-r27',
  description: 'Round 27: six lanes fix the 15 CRs left after round 26 and Eric\'s rulings of 11-15 (two Opus lanes for the two rulings that are design builds, four Sonnet lanes for the rest, all at high effort); fixer then reviewer per item, each lane gated and landed on r27-staging',
  phases: [
    { title: 'Fix' },
    { title: 'Review' },
    { title: 'Finish' },
  ],
}
const LANES = [
 {
  "lane": "27a",
  "model": "opus",
  "theme": "what a retired body of a dynamic module still means after a reload: its own abstract types and the impls its functions reach (graphix-types/src/env.rs, graphix-compiler/src/node/module.rs, the abstract ids)",
  "items": [
   {
    "id": "retired-body-outside-dispatch-01",
    "sev": "bug/low",
    "ctx": "Eric ruled D38 (b) today (~/ptmp/cr-discuss.md, Ruled 11-15: read the item in full, with what (a) and (c) were). Build it: an abstract type that a dynamic module's BODY declares and its interface does not is its load's own: its abstract id takes the load, and its core impls (Eq, Ord, Display, Cast) stay registered while a function of that load lives. A type the INTERFACE declares stays one type across reloads, compared by the impl registered now. The witness is ~/ptmp/cr29/scratch/r23/23e/retired-body-trait-dispatch-01/rev/p1.gx (written with a `sandbox` clause: drop it and give the sig its imports, see the brief): `alive` must stay ep + 1 after the reload. Constraints the coordinator will check: (1) an id a program or an image can see is the same in every process and survives a warm start (run the witness twice with the image cache on, and lang::image); no raw counter in a printed type or an error; (2) lib_tests::leaks: a dropped load's impls and types go when its last function does, and not before; add the leak pin for a load-own type; (3) the fuzzer agrees (`gxf check` on the pins); (4) design/module_system.md and design/nominal_abstract_types.md say the rule; (5) checkcost. This changes semantics: say 'needs a soak'. If the load cannot be made part of the id without breaking the image or a printed type, stop and report BLOCKED with the witness."
   },
   {
    "id": "escaped-fn-method-forward-sibling-01",
    "sev": "bug/low",
    "ctx": "Same file as the item before yours; its note says it fails on base too. Run after that item's commit is in the lane."
   }
  ]
 },
 {
  "lane": "27b",
  "model": "opus",
  "theme": "the cost of slice arms that take each element apart over an unannotated parameter: the per-member narrowing and the unions it leaves (graphix-types/src/typ/tvar.rs narrow_per_member, setops.rs walks_alike and Leaves)",
  "items": [
   {
    "id": "slice-arms-composite-member-cost-01",
    "sev": "perf/low",
    "ctx": "Eric ruled D44 today: fix this one (the other three cost residuals were accepted and deleted; ~/ptmp/cr-discuss.md, Ruled 11-15). Three rounds of partial fixes are on the CR; read all of its notes first. The last (lane 26f) names what would end it: a narrowing that gives a union of members that are one type the result it gives one of them, so the union keeps them as one. Two earlier tries are the constraints: skipping a member that is one type with one walked changed the types the REPL prints (p0480.repl in the CR), and cutting the union to its normal form after an arm refused a valid program (the pin the CR names). Both must hold as they are. This is a rule inside the narrowing, so write it down in design/tvar_constraints.md (or select_coverage.md) in the same commit, and pin it with a unit test that counts walks as the earlier partial fixes did. Probes and the generator: ~/ptmp/cr29/scratch/r26/26f/slice-arms/ (gen3.py arrelem 16 / 20 and tupelem 24: 5.0 / 12.0 / 6.2 G on the round 26 tip, 0.86 over a written parameter). Cost item rules: reproduce the CR's measurement on base-r27 first (instructions:u, debug build, --no-cache). The fix must not change any verdict (census 0/0) and must keep the pins of the commits that added the work. Report before and after counts for the CR's own program, `checkcost`, deep_nesting and guicheck. Also run typemorph-scan 1500 and tighten the deep_nesting budget pin to what you reach. Do not trade a verdict or a printed type for the cost: if the rule you find changes either, stop and report PARTIAL with the witness."
   },
   {
    "id": "chain-ends-thread-local-01",
    "sev": "structure/low",
    "ctx": "Lane 26f added the thread-local this CR names as part of the slice-arms work; fix it after the item before yours, on what that item left, and keep its pin and its measured cost (report both)."
   }
  ]
 },
 {
  "lane": "27c",
  "model": "sonnet",
  "theme": "bounds on type variables: refusals that name the annotation (graphix-compiler/src/node/callsite.rs Widening, graphix-types/src/typ/contains.rs, typ/tvar.rs)",
  "items": [
   {
    "id": "bound-var-no-widen-01",
    "sev": "bug/low",
    "ctx": "Eric ruled D40 (b) today (~/ptmp/cr-discuss.md, Ruled 11-15, read it in full): keep the refusal and make it name the annotation; a variable only bounds hold does NOT widen. The message says: the variable is held only by the bounds of the parameters, an argument before this one decided it narrower than this argument holds, annotate that argument with a type that holds both. The 42 two-deep cases get the same note at the middle bound. Lane 25d's prototype of (b) and its generator are in ~/ptmp/cr29/scratch/r25/25d/bvnw/ (about 25 lines). No verdict may change anywhere: census 0/0 and the generator's 4,800 programs alike. Pin the message and the annotated twin that runs; add a `graphix,cases` line to the skill's generics.md."
   },
   {
    "id": "bound-union-binds-argument-early-01",
    "sev": "bug/low",
    "ctx": "Eric ruled D39 (a) today (~/ptmp/cr-discuss.md, Ruled 11-15): the early bind stays; the refusal names the value to annotate. `let f = 'x: (['a, null], i64) |y: 'x| y; let g = |u| f((u, u + 1)); g(1)` stays refused, and its message says to annotate `u` (`|u: i64|` runs). No verdict change (census 0/0). Notes and the two attempts that were dropped: ~/ptmp/cr29/scratch/r24/24c/buba/. Pin the message and the annotated twin."
   },
   {
    "id": "declared-bound-doubled-01",
    "sev": "readability/low",
    "ctx": "Eric ruled D43 item 4 (b) today (~/ptmp/cr-discuss.md, Ruled 11-15): a body that needs more of a declared variable than its declared bound is refused, naming the bound to write. `'c: Any |y: 'c| f(y)` over an `f` that needs `Number` is refused until the signature says `'c: Number`; nothing is tightened quietly, so the doubled print (`'q: T + T`) goes with it. CENSUS FIRST, both repos (stdlib, the book's examples, ../netidx): if the rule needs a new annotation in the stdlib, the book's examples or netidx-admin, do not add it: stop, record the files and the count on the CR with the patch saved under ~/ptmp/cr29/scratch/r27/27c/, and report BLOCKED (it goes back to Eric). Test fixtures alone are rewritten, and your report lists each. Pin the refusal and the twin that declares the bound; add the rule to design/tvar_constraints.md and, if it is a must-reject rule, its family to design/must_reject.md and typemorph in the same commit; a `graphix,cases` line in generics.md. Needs a soak."
   },
   {
    "id": "bound-chain-array-member-01",
    "sev": "bug/low"
   }
  ]
 },
 {
  "lane": "27d",
  "model": "sonnet",
  "theme": "a module's import tables and declarations across reloads and redeclarations (graphix-compiler/src/node/module.rs, node/compiler.rs, graphix-types/src/env.rs names and InputTables)",
  "items": [
   {
    "id": "reload-displaced-names-01",
    "sev": "bug/medium",
    "ctx": "Found by lane 26a's review of the displaced-table read. The dynamic module code changed today (a body's view is built from its sig's imports, Env::imported_view; no sandbox): re-read Module::compile_dynamic before you start, and give every dynamic fixture's sig the imports its body needs."
   },
   {
    "id": "file-module-redeclare-01",
    "sev": "bug/medium"
   }
  ]
 },
 {
  "lane": "27e",
  "model": "sonnet",
  "theme": "functions that outlive the scope that made them: which impls they keep and which view a run-time bind checks under (graphix-compiler/src/node/lambda.rs capture_names and capture_impls, node/callsite.rs)",
  "items": [
   {
    "id": "escaped-fn-reach-capture-01",
    "sev": "bug/low",
    "ctx": "Lane 26a cut the cost of the walks this CR sits beside (Type::named_traits takes a trait only from a filled cell; capture_names reads captured_ids): keep checkcost flat (report it) and the leak pins of escaped-fn-dropped-bound-01 and escaped-fn-dropped-impl-01 passing and failing without their fixes."
   },
   {
    "id": "escaped-fn-runtime-bind-view-01",
    "sev": "bug/low"
   }
  ]
 },
 {
  "lane": "27f",
  "model": "sonnet",
  "theme": "three holes in the check: a tie between two unions of functions, a typedef written above the trait it names, a builtin alias something writes (graphix-types/src/typ/setops.rs, typ/mod.rs, graphix-compiler/src/node/bind.rs)",
  "items": [
   {
    "id": "alternative-members-tie-weld-01",
    "sev": "bug/low",
    "ctx": "The residual of alternative-members-pair-order-01 (lane 26f): four distinct undecided variables are refused today, which is sound. What the CR wants is the refusal naming the annotation, which needs an error where `Identity` returns a bool. If that plumbing is more than the CR's own fix, note what it would take and report PARTIAL; do not accept the program by picking a pairing."
   },
   {
    "id": "typedef-forward-trait-type-01",
    "sev": "bug/low",
    "ctx": "`type T = Array<Sh>; trait Sh {..}` is accepted and runs; the same two statements in the other order are refused. The sound direction is the refusal: a trait is not a type. Census both repos before refusing anything new."
   },
   {
    "id": "builtin-alias-written-01",
    "sev": "bug/low",
    "ctx": "The check accepts a program the run refuses: fix it at the check, by a refusal that names what to write (pin both sides)."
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
  `Read /home/eric/ptmp/cr29/briefs/common27.md first and follow it. Your role: ${role}. Your lane: ${L} (worktree /home/eric/proj/graphix-lanes/lane${L}, branch r27-${L.slice(2)}). cd there before anything else.`
const say = r => (r ? `status ${r.status}, commit ${r.commit}\n${r.report}` : null)
const DIED = 'The agent before you died without a report. Inspect the worktree: uncommitted changes (git status) belong to it; judge whether they are a usable fix (finish, pin and commit it as it would have) or discard them by reverting only the files it touched for this item.'
const st = r => (r ? r.status : 'DIED')

async function runLane(lane) {
  const L = lane.lane
  const m = { model: lane.model, effort: 'high' }
  const results = []
  for (const it of lane.items) {
    const ctx = it.ctx ? `\n\nWhat the coordinator adds (a guide, not a ruling; the code wins, and where it names a ruling of Eric's, read that item in ~/ptmp/cr-discuss.md in full):\n${it.ctx}` : ''
    const done = results.map(r => `- ${r.id}: ${r.kind === 'xcr' ? 'reviewed' : 'fixer ' + st(r.fixer)}${r.reviewers.length ? ' / ' + r.reviewers.map(st).join(', ') : ''}`).join('\n')
    const before = done ? `\n\nEarlier in this lane (their commits are under yours; their reports are in ~/ptmp/cr29/r27/log.md):\n${done}` : ''
    const what = it.kind === 'task'
      ? `Your item is a TASK, not a CR: ${it.title} (name it "${it.id}" in your commit and log entry).`
      : `Your CR: ${it.id} (${it.sev}). Read it with \`cr show ${it.id}\`.`
    let fix = null
    if (it.kind !== 'xcr') {
      fix = await agent(
`${head('FIXER', L)} The lane's theme: ${lane.theme}.

${what}${ctx}${before}

Other items in your lane are handled by other agents before or after you; do not fix them, but you may note what you learn on a CR with \`cr note --as claude\`.`,
        { label: `fix:${L}:${it.id}`, phase: 'Fix', schema: OUT, ...m })
    }
    const lenses = it.lenses || ['']
    const reviewers = []
    let prior = ''
    for (const lens of lenses) {
      const under = it.kind === 'xcr'
        ? `The item under review is the XCR ${it.id} (${it.sev}): read it with \`cr show ${it.id}\`. Its fix is already on main (see the brief, An XCR item); there is no fixer's report.`
        : it.kind === 'task'
          ? `The item under review is the TASK "${it.id}": ${it.title}.`
          : `The CR under review: ${it.id} (${it.sev}).`
      const rev = await agent(
`${head('REVIEWER', L)} The lane's theme: ${lane.theme}.

${under}${ctx}${lens ? `\n\nYour lens for this review (another reviewer takes the others): ${lens}` : ''}${it.kind === 'xcr' ? '' : `\n\nThe fixer's report:\n\n${say(fix) || DIED}`}${prior}${before}`,
        { label: `review:${L}:${it.id}${lenses.length > 1 ? ':' + (reviewers.length + 1) : ''}`, phase: 'Review', schema: OUT, ...m })
      reviewers.push(rev)
      prior += `\n\nAn earlier reviewer's report (its commits are in the worktree; do not delete the XCR again if it is gone, and re-check what it changed):\n\n${say(rev) || 'It died without a report: check git status and git log for what it left.'}`
    }
    results.push({ id: it.id, kind: it.kind || 'cr', fixer: fix, reviewers })
    log(`${L} ${it.id}: ${it.kind === 'xcr' ? '' : 'fixer ' + st(fix) + ', '}review ${reviewers.map(st).join(', ')}`)
  }
  const summary = results.map(r => `- ${r.id}: ${r.kind === 'xcr' ? 'XCR' : 'fixer ' + st(r.fixer)}, reviewer ${r.reviewers.map(st).join(', ')}`).join('\n')
  const fin = await agent(
`${head('FINISHER', L)} The lane's theme: ${lane.theme}.

Your lane's items and their outcomes:
${summary}

In your report, list: every item of the lane that is still a CR or an XCR at your tip and why (\`cr list\` in your worktree, against the list above); what needs a soak; which refusals the census showed (every file newly refused or newly accepted); and every annotation a lane agent added to the stdlib, the book or ../netidx.`,
    { label: `finish:${L}`, phase: 'Finish', schema: OUT, ...m })
  return { lane: L, results, finisher: fin }
}

return await parallel(LANES.map(lane => () => runLane(lane)))
