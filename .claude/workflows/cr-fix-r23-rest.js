export const meta = {
  name: 'cr-fix-r23-rest',
  description: 'Round 23, the rest: the 26 agents of lanes 23a, 23b and 23c that an expired login killed (fixer then reviewer per item, each lane gated and landed on r23-staging)',
  phases: [
    { title: 'Fix' },
    { title: 'Review' },
    { title: 'Finish' },
  ],
}
const LANES = [
 {
  "lane": "23a",
  "theme": "argument placement that follows the order of parameters (callsite.rs Widening, contains.rs union members)",
  "earlier": "- choice-widen-order-01: fixer DONE / reviewer CORRECTED, CORRECTED\n- choice-within-arg-order-01: fixer DONE / reviewer CORRECTED\n- widen-within-arg-order-01: fixer DONE / reviewer CORRECTED\n- literal-element-open-copy-01: fixer DONE / reviewer CORRECTED\n- wrapper-widen-order-01: fixer DONE / reviewer CORRECTED\n- bound-variable-arg-order-01: fixer DONE / reviewer CORRECTED",
  "items": [
   {
    "id": "met-default-order-verdict-01",
    "ctx": "Lane 23a's first item built Eric's order-free placement rule (D32 follow-up (a)). Run this CR's probes on your lane's build before anything else: the rule may have closed it (then `cr x` with a note naming the pin that covers it) or changed what it shows.",
    "sev": "bug/low",
    "skipFix": true,
    "fixReport": "status DONE, commit 1ce8f2715\n**What was wrong.** Defaults of functions met into one type were judged in written order, each narrowing the shared label, so ord2/ord3 were refused and ord1/ord4 ran. On the lane the call path had become order-dependent too (ord6 refused): the label's cell is the binding's, left to its first use since wrapper-widen-order-01.\n\n**Fix** (`graphix-compiler/src/node/callsite.rs`). Where two or more defaults a site judges share a label, all compile before any is judged, and each variable the labels leave undecided and hold only as data takes the widest of what the decided defaults give it (`widest_defaults`, called from `judge_defaults`, used by both paths). One definition's defaults are judged as before. ord1..ord6 all check.\n\n**Pins.** 8 fixtures in `lang::functions::met_defaults_*` (32 runs) fail with `widest_defaults` off; twins pass either way. Skill cases and `design/tvar_constraints.md` updated.\n\n**Measurements.**\n- Generated families (one program per order of the lambdas): order-dependent 167/312 and 275/1092 on base-r23, 33 and 49 now.\n- Census 2962 files: 0 verdict, 0 message change against the lane before.\n- All 1394 accepted programs of the first set run alike under ELAB_AUDIT and NO_SUBST; a 715-program sample of the second ran under ELAB_AUDIT only.\n- graphix-tests lib 19368, compiler 78, examples_compile 7 pass; regress 580/0; typemorph-scan 0 flips.\n- guicheck: base 41.39 G, before 41.46/41.53 G, after 41.43/41.46 G.\n\n**Newly refused** (one shape): an undecided default wider than the decided ones, written first, at a formal (`(n, [])` before `(1, [\"s\"])`). base-r23 already refused it at a call; the message names the annotation; pinned with its annotated twin.\n\n**Judged myself.**\n- Chose \"widest default\" over \"refuse differing defaults\" (D7 (b), D32).\n- Undecided defaults give nothing, as waiting arguments do.\n- Still order-dependent: new CR `met-first-literal-apart-01` (first lambda of an array literal judged apart at a hiding formal, 16 families), and function-typed defaults (33; noted on `declared-var-arg-widen-order-01`).\n\nNeeds a soak. A farm link of `graphix` needed libssl.so.4, absent on ryouko; I relinked with `RUSTC_DIST=off`. Probes: `/home/eric/ptmp/cr29/scratch/r23/23a/mdo/`.",
    "note": "The reviewer before you died of an API error (an expired login) without a report. The worktree is clean and it committed nothing, so start the review afresh."
   },
   {
    "id": "undecided-into-decided-member-01",
    "ctx": "Lane 23a's first item built Eric's order-free placement rule (D32 follow-up (a)). Run this CR's probes on your lane's build before anything else: the rule may have closed it (then `cr x` with a note naming the pin that covers it) or changed what it shows. This one and undecided-into-two-decided-01 are about an UNDECIDED type at a union (contains.rs), which the ruling does not cover: Eric's standing rule for it is D8fu2 (c), refuse where a member is picked by order.",
    "sev": "bug/medium"
   },
   {
    "id": "undecided-into-two-decided-01",
    "ctx": "Lane 23a's first item built Eric's order-free placement rule (D32 follow-up (a)). Run this CR's probes on your lane's build before anything else: the rule may have closed it (then `cr x` with a note naming the pin that covers it) or changed what it shows.",
    "sev": "bug/medium"
   },
   {
    "id": "union-prim-member-whole-01",
    "ctx": "Lane 23a's first item built Eric's order-free placement rule (D32 follow-up (a)). Run this CR's probes on your lane's build before anything else: the rule may have closed it (then `cr x` with a note naming the pin that covers it) or changed what it shows.",
    "sev": "bug/medium"
   },
   {
    "id": "fn-annotation-bound-order-01",
    "ctx": "Lane 23a's first item built Eric's order-free placement rule (D32 follow-up (a)). Run this CR's probes on your lane's build before anything else: the rule may have closed it (then `cr x` with a note naming the pin that covers it) or changed what it shows.",
    "sev": "bug/low"
   },
   {
    "id": "pattern-union-order-01",
    "ctx": "Lane 23a's first item built Eric's order-free placement rule (D32 follow-up (a)). Run this CR's probes on your lane's build before anything else: the rule may have closed it (then `cr x` with a note naming the pin that covers it) or changed what it shows.",
    "sev": "risk/low"
   },
   {
    "id": "union-nosubst-order-01",
    "ctx": "Lane 23a's first item built Eric's order-free placement rule (D32 follow-up (a)). Run this CR's probes on your lane's build before anything else: the rule may have closed it (then `cr x` with a note naming the pin that covers it) or changed what it shows.",
    "sev": "risk/low"
   },
   {
    "id": "decided-arg-waits-01",
    "ctx": "Lane 23a's first item built Eric's order-free placement rule (D32 follow-up (a)). Run this CR's probes on your lane's build before anything else: the rule may have closed it (then `cr x` with a note naming the pin that covers it) or changed what it shows. It was reopened as partial for the 76 order-dependent families and for GRAPHIX_NO_SUBST=1; say exactly what is left after this lane's work.",
    "sev": "bug/low"
   }
  ]
 },
 {
  "lane": "23b",
  "theme": "instances the check accepted and the build refused (lambda.rs, fntyp.rs held_at, settle.rs, data.rs)",
  "earlier": "- construct-lower-merge-01: fixer DONE / reviewer CORRECTED, CORRECTED\n- inst-bound-order-01: XCR / reviewer CORRECTED\n- open-param-let-arg-01: XCR / reviewer CORRECTED\n- inst-bare-union-never-01: fixer DONE / reviewer CORRECTED\n- alias-instance-signature-01: fixer STALE / reviewer CONFIRMED\n- open-instance-signature-01: fixer DONE / reviewer ACCEPTED\n- runtime-bind-fn-union-01: fixer DONE / reviewer CORRECTED\n- trait-dispatch-equal-members-01: fixer DONE / reviewer CORRECTED\n- bound-chain-conjunct-cells-01: fixer DONE / reviewer CORRECTED\n- union-bound-two-takers-01: fixer DONE / reviewer CORRECTED",
  "items": [
   {
    "id": "typedef-return-defaults-01",
    "sev": "bug/medium",
    "note": "The fixer before you died of an API error (an expired login) with no report and no log entry. It had committed 00769c243, which X's the CR with a note (`cr show typedef-return-defaults-01`), and it left uncommitted changes in six files of the worktree (a copy of that diff: ~/ptmp/cr29/r23/23b-typedef-wip.patch): they make the type of a binding something writes take a written default's type (`Narrowing::Written`, pins `lang::functions::default_decides_a_written_bindings_label` and its neighbours), and no report says why it went on to that. You are this item's fixer now: verify the commit as a fixer would its own work (the probes, the pins failing without it, the census, typemorph-scan, guicheck), then judge the uncommitted part: finish, pin and commit it if it is right and belongs (in a commit of its own, saying which CR it serves; the lane's next item, connect-union-defaults-01, is about a lambda written to a binding and has its own fixer after you, so leave that CR live and `cr note` it with what the commit does for it), or discard it by reverting exactly those six files to HEAD. Do not leave the worktree dirty."
   },
   {
    "id": "connect-union-defaults-01",
    "sev": "bug/medium"
   }
  ]
 },
 {
  "lane": "23c",
  "theme": "checks that do not return or cost without bound, and one soundness hole (contains.rs, setops.rs, cast.rs, settle.rs)",
  "earlier": "- bound-holds-own-cell-01: fixer DONE / reviewer CORRECTED\n- nov12a-crash: fixer DONE / reviewer CORRECTED\n- diff-partial-residual-growth-01: fixer DONE / reviewer CORRECTED\n- shallow-any-part-01: fixer DONE / reviewer CORRECTED\n- typedef-import-shadow-01: fixer DONE / reviewer CORRECTED\n- nested-signature-hang-01: fixer DONE / reviewer ACCEPTED\n- alias-bound-cycle-01: fixer DONE / reviewer CORRECTED\n- data-positions-paths-01: fixer DONE / reviewer CORRECTED\n- open-app-commit-trials-01: fixer DONE / reviewer CORRECTED",
  "items": [
   {
    "id": "cell-addr-keys-01",
    "sev": "risk/low"
   },
   {
    "id": "defer-provisional-commit-01",
    "sev": "risk/low"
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
  `Read /home/eric/ptmp/cr29/briefs/common23.md first and follow it. Your role: ${role}. Your lane: ${L} (worktree /home/eric/proj/graphix-lanes/lane${L}, branch r23-${L.slice(2)}). cd there before anything else.`
const say = r => (r ? `status ${r.status}, commit ${r.commit}\n${r.report}` : null)
const DIED = 'The agent before you died without a report. Inspect the worktree: uncommitted changes (git status) belong to it; judge whether they are a usable fix (finish, pin and commit it as it would have) or discard them by reverting only the files it touched for this item.'
const st = r => (r ? r.status : 'DIED')

async function runLane(lane) {
  const L = lane.lane
  const results = []
  for (const it of lane.items) {
    const ctx = it.ctx ? `\n\nWhat the coordinator adds (a guide, not a ruling; the code wins, and where it names a ruling of Eric's, read that item in ~/ptmp/cr-discuss.md in full):\n${it.ctx}` : ''
    const note = it.note ? `\n\nHow this item stands: ${it.note}` : ''
    const done = results.map(r => `- ${r.id}: ${r.fixer === undefined ? 'fixer DONE' : 'fixer ' + st(r.fixer)} / reviewer ${r.reviewers.map(st).join(', ')}`).join('\n')
    const before = `\n\nEarlier in this lane (their commits are under yours; their reports are in ~/ptmp/cr29/r23/log.md). The round's first run lost its login part way through this lane, and you are part of the run that finishes it:\n${lane.earlier}${done ? '\n' + done : ''}`
    const what = `Your CR: ${it.id} (${it.sev}). Read it with \`cr show ${it.id}\`.`
    let fix
    let fixSaid
    if (it.skipFix) {
      fixSaid = it.fixReport
    } else {
      fix = await agent(
`${head('FIXER', L)} The lane's theme: ${lane.theme}.

${what}${ctx}${note}${before}

Other items in your lane are handled by other agents before or after you; do not fix them, but you may note what you learn on a CR with \`cr note --as claude\`.`,
        { label: `fix:${L}:${it.id}`, phase: 'Fix', schema: OUT })
      fixSaid = say(fix) || DIED
    }
    const rev = await agent(
`${head('REVIEWER', L)} The lane's theme: ${lane.theme}.

The CR under review: ${it.id} (${it.sev}).${ctx}${it.skipFix ? note : ''}

The fixer's report:

${fixSaid}${before}`,
      { label: `review:${L}:${it.id}`, phase: 'Review', schema: OUT })
    results.push({ id: it.id, fixer: fix, reviewers: [rev] })
    log(`${L} ${it.id}: ${it.skipFix ? '' : 'fixer ' + st(fix) + ', '}review ${st(rev)}`)
  }
  const summary = lane.earlier + '\n' + results.map(r => `- ${r.id}: ${r.fixer === undefined ? 'fixer DONE' : 'fixer ' + st(r.fixer)} / reviewer ${r.reviewers.map(st).join(', ')}`).join('\n')
  const fin = await agent(
`${head('FINISHER', L)} The lane's theme: ${lane.theme}.

Your lane's items and their outcomes:
${summary}

Five other lanes (23d to 23h, 171 commits) have landed on r23-staging since your lane branched, many in the files your lane changed, so expect \`land23\` to ask for a rebase with conflicts: resolve each keeping both lanes' intent, and where two lanes changed one rule, read both commits and their log entries before choosing.

In your report, list: every item of the lane that is still a CR or an XCR at your tip and why (\`cr list\` in your worktree, against the list above); what needs a soak; which refusals the census showed (every file newly refused or newly accepted); and every annotation a lane agent added to the stdlib, the book or ../netidx.`,
    { label: `finish:${L}`, phase: 'Finish', schema: OUT })
  return { lane: L, results, finisher: fin }
}

return await parallel(LANES.map(lane => () => runLane(lane)))
