export const meta = {
  name: 'cr-fix-r26',
  description: 'Round 26: eight lanes fix the 30 CRs left after round 25 and its soak (one Opus lane for the high-severity cost CRs, seven Sonnet lanes for the rest, all at high effort); fixer then reviewer per item, each lane gated and landed on r26-staging',
  phases: [
    { title: 'Fix' },
    { title: 'Review' },
    { title: 'Finish' },
  ],
}
const LANES = [
 {
  "lane": "26a",
  "model": "opus",
  "theme": "what round 25 added to every program's check: a walk for trait bounds at every definition and a locked lookup at every name level, and the kept-impl machinery beside them (graphix-types/src/env.rs, typ/mod.rs named_traits, graphix-compiler/src/node/lambda.rs capture_names)",
  "items": [
   {
    "id": "bound-traits-walk-cost-01",
    "sev": "perf/high",
    "ctx": "The target is the stdlib's check back at its cost before commit 49f65efbf (an empty program: 740.9M instructions, see ~/ptmp/cr29/r25/costbisect.out and costbisect.sh, which you may copy and point at your lane), with every pin of escaped-fn-dropped-bound-01 and escaped-fn-dropped-impl-01 (lib_tests::leaks, lang::modules, lang::traits) still passing and failing without their fixes. Prefer a record made once where a typedef or a signature is declared over a memo keyed by an address. A cost item: reproduce the CR's measurement on base-r26 first (instructions:u, debug build, --no-cache). The fix must not change any verdict (census 0/0) and must keep the pins of the commits that added the work. Report before and after counts for the CR's own program, `checkcost`, deep_nesting and guicheck. If what remains needs a design change, measure it, note it, and report PARTIAL."
   },
   {
    "id": "displaced-names-lookup-01",
    "sev": "perf/medium",
    "ctx": "Measure after the item before yours landed in the lane. The target is root-module-table-01's cost gone from a program that deletes no module (766.7M -> 775.4M was its step), its pins (lib_tests::leaks, lang::modules) still passing and failing without the fix. A cost item: reproduce the CR's measurement on base-r26 first (instructions:u, debug build, --no-cache). The fix must not change any verdict (census 0/0) and must keep the pins of the commits that added the work. Report before and after counts for the CR's own program, `checkcost`, deep_nesting and guicheck. If what remains needs a design change, measure it, note it, and report PARTIAL."
   },
   {
    "id": "escaped-fn-dropped-impl-outside-01",
    "sev": "bug/low",
    "ctx": "Same machinery as the two items before yours (Env::kept_impls, capture_impls); whatever you add must not bring their cost back: run `checkcost` and report it."
   }
  ]
 },
 {
  "lane": "26b",
  "model": "sonnet",
  "theme": "a call's omitted labeled defaults and a trait method's own types: the check accepts and the bind or the instance refuses (node/callsite.rs check_omitted_defaults, decided_method; node/traits.rs)",
  "items": [
   {
    "id": "omitted-default-union-instance-01",
    "sev": "bug/medium",
    "ctx": "Found by soak nov14b; the findings are fuzz/pending-triage/nov14b/ryouko/divergence_000005.gx and washu-chan/divergence_000001.gx in the MAIN checkout (read-only for you). The bar: the check and the build agree. Either the check refuses the call naming the annotation (the default's parameter type, or the argument), or the instance takes what the check decided; no pick among the union's members by order. Add the minimized program to graphix-fuzz/findings/ as a pin when fixed (fusecheck --bless and regress --bless through gxf from the worktree's root, rebuild, regress clean; the brief says how)."
   },
   {
    "id": "trait-call-union-omitted-default-01",
    "sev": "bug/medium"
   },
   {
    "id": "default-raise-open-var-01",
    "sev": "bug/medium"
   },
   {
    "id": "method-written-variable-union-member-01",
    "sev": "bug/low"
   }
  ]
 },
 {
  "lane": "26c",
  "model": "sonnet",
  "theme": "select coverage: what the arms cover and which arm is dead, over tuples, variants, slices and referents (node/select.rs Reach, design/select_coverage.md)",
  "items": [
   {
    "id": "bool-beside-slice-product-cover-01",
    "sev": "bug/low"
   },
   {
    "id": "decided-any-tag-cover-01",
    "sev": "bug/low"
   },
   {
    "id": "variant-dead-arm-unannotated-01",
    "sev": "bug/low"
   },
   {
    "id": "pool-covered-member-cell-typed-01",
    "sev": "bug/low"
   }
  ]
 },
 {
  "lane": "26d",
  "model": "sonnet",
  "theme": "select typing: what a pattern's parts and a written test's variables are typed as, and what the arms' settle costs (node/select.rs, node/pattern.rs)",
  "items": [
   {
    "id": "written-variable-settle-first-01",
    "sev": "bug/low",
    "ctx": "Its blocker written-variable-twice-open-01 was closed in round 25 (commits 5c7f331d0, a76d2874e): read what that refusal now covers before deciding what is left."
   },
   {
    "id": "variant-all-wildcard-part-01",
    "sev": "bug/low"
   },
   {
    "id": "standing-tests-bind-names-01",
    "sev": "bug/low"
   },
   {
    "id": "tuple-arms-settle-cost-01",
    "sev": "perf/low",
    "ctx": "Round 25's payload-bind fix made 200 pairs of `A(k, null)/`A(k, x) cost 2.1G -> 10.4G (the CR's last note). A cost item: reproduce the CR's measurement on base-r26 first (instructions:u, debug build, --no-cache). The fix must not change any verdict (census 0/0) and must keep the pins of the commits that added the work. Report before and after counts for the CR's own program, `checkcost`, deep_nesting and guicheck. If what remains needs a design change, measure it, note it, and report PARTIAL."
   }
  ]
 },
 {
  "lane": "26e",
  "model": "sonnet",
  "theme": "the type relation: bounds that share a variable, members of a value met in order, and what a choice between members costs (typ/contains.rs)",
  "items": [
   {
    "id": "bound-part-lower-regress-01",
    "sev": "bug/medium",
    "ctx": "A regression of round 25's commit 3157516bb (bound-part-merges-declared-01), which newly accepts 6 of 960 generated wrappers and whose three pins lang::types::declared_variable_under_two_unions_* must keep passing. The fix accepts the CR's program again without losing those. If the two cannot both hold, note why and report BLOCKED; do not revert 3157516bb."
   },
   {
    "id": "value-members-one-cell-order-01",
    "sev": "bug/medium",
    "ctx": "D36 (cr-discuss, read it): a verdict that depends on the order of PARAMETERS, positions or parts is no defect; a pick among a union's members by their POSITION in the union is one, and its fix is a refusal that names the annotation, never a wait or a search. Decide first which of the two this CR records; if it is only the first, say so and close it by the ruling (delete the CR, cite D36). This one is PARTIAL from round 25: read its last notes for what remains (named unions' parts, the `&mut` form, the bottom-cell form)."
   },
   {
    "id": "take-member-trials-01",
    "sev": "perf/low",
    "ctx": "A cost item: reproduce the CR's measurement on base-r26 first (instructions:u, debug build, --no-cache). The fix must not change any verdict (census 0/0) and must keep the pins of the commits that added the work. Report before and after counts for the CR's own program, `checkcost`, deep_nesting and guicheck. If what remains needs a design change, measure it, note it, and report PARTIAL."
   },
   {
    "id": "chainbounds-quadratic-01",
    "sev": "perf/low",
    "ctx": "A cost item: reproduce the CR's measurement on base-r26 first (instructions:u, debug build, --no-cache). The fix must not change any verdict (census 0/0) and must keep the pins of the commits that added the work. Report before and after counts for the CR's own program, `checkcost`, deep_nesting and guicheck. If what remains needs a design change, measure it, note it, and report PARTIAL."
   }
  ]
 },
 {
  "lane": "26f",
  "model": "sonnet",
  "theme": "settling and joining: a definition's close, alternatives joined by a select, and slice arms over composite members (typ/settle.rs, typ/normalize.rs, typ/tvar.rs)",
  "items": [
   {
    "id": "lower-into-kept-rigid-dropped-01",
    "sev": "bug/medium"
   },
   {
    "id": "block-read-optional-callback-01",
    "sev": "bug/low",
    "ctx": "Found by soak nov14b as a typemorph block-wrap flip (fuzz/pending-triage/nov14b/washu-chan/typeflip_000002.gx in the MAIN checkout). Decide first which verdict is right by the rules for when a binding stays generic (CLAUDE.md, `let rec is monomorphic`; ide/skills/graphix-lang/generics.md): a `let` of a block whose value is a read of a generic name. The two forms must agree."
   },
   {
    "id": "alternative-members-pair-order-01",
    "sev": "bug/low",
    "ctx": "D36 (cr-discuss, read it): a verdict that depends on the order of PARAMETERS, positions or parts is no defect; a pick among a union's members by their POSITION in the union is one, and its fix is a refusal that names the annotation, never a wait or a search. Decide first which of the two this CR records; if it is only the first, say so and close it by the ruling (delete the CR, cite D36)."
   },
   {
    "id": "alternative-slice-join-undecided-01",
    "sev": "bug/low"
   },
   {
    "id": "slice-arms-composite-member-cost-01",
    "sev": "perf/low",
    "ctx": "A cost item: reproduce the CR's measurement on base-r26 first (instructions:u, debug build, --no-cache). The fix must not change any verdict (census 0/0) and must keep the pins of the commits that added the work. Report before and after counts for the CR's own program, `checkcost`, deep_nesting and guicheck. If what remains needs a design change, measure it, note it, and report PARTIAL."
   }
  ]
 },
 {
  "lane": "26g",
  "model": "sonnet",
  "theme": "what a synthesized expression, a refusal or its advice says (node/compiler.rs eta_dispatcher, node/pattern.rs, compiler/lib.rs)",
  "items": [
   {
    "id": "eta-label-hides-method-01",
    "sev": "bug/low",
    "ctx": "Round 25's fix (the expansion's body naming `#bind::N`) was undone after the soak: read the CR's last note and the brief's `Nothing internal reaches a program or an image by name`. A fix that holds prints as the program wrote it (`println(Collection::fold)` must print `Collection::fold(self, init, f)` in the body, the same in every process; pin graphix-fuzz/findings/eta-method-value-nov2026) and survives an image (run fuzz/pending-triage/nov14b/ryouko/divergence_000004.gx from the MAIN checkout through `gxf <L> check`: no DIVERGENCE). If no such fix is local, report BLOCKED with what a reference kind the printer and the image codec both know would take."
   },
   {
    "id": "abstract-tag-first-advice-01",
    "sev": "bug/low"
   },
   {
    "id": "open-member-name-01",
    "sev": "readability/low"
   }
  ]
 },
 {
  "lane": "26h",
  "model": "sonnet",
  "theme": "the fuzzer's transforms, test harness waits, and a cost left in elaboration (graphix-fuzz/src/typemorph.rs, stdlib/graphix-package-tui tests, graphix-shell/tests/deep_nesting.rs)",
  "items": [
   {
    "id": "let-inline-raise-into-lambda-01",
    "sev": "test-gap/low",
    "ctx": "A fuzzer defect, not a checker one: the refusal is right. Fix the transform, add a unit test beside the transform's others that the candidate is not produced, and run `gxf <L> typemorph` on fuzz/pending-triage/nov14b/ryouko/typeflip_000006.gx (MAIN checkout): no flip. Check whether let-extract has the mirror defect (moving a raise OUT of a lambda)."
   },
   {
    "id": "harness-wall-deadlines-child-01",
    "sev": "risk/low"
   },
   {
    "id": "chainbounds-elab-alias-01",
    "sev": "perf/low",
    "ctx": "A cost item: reproduce the CR's measurement on base-r26 first (instructions:u, debug build, --no-cache). The fix must not change any verdict (census 0/0) and must keep the pins of the commits that added the work. Report before and after counts for the CR's own program, `checkcost`, deep_nesting and guicheck. If what remains needs a design change, measure it, note it, and report PARTIAL."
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
  `Read /home/eric/ptmp/cr29/briefs/common26.md first and follow it. Your role: ${role}. Your lane: ${L} (worktree /home/eric/proj/graphix-lanes/lane${L}, branch r26-${L.slice(2)}). cd there before anything else.`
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
    const before = done ? `\n\nEarlier in this lane (their commits are under yours; their reports are in ~/ptmp/cr29/r26/log.md):\n${done}` : ''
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
