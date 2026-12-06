export const meta = {
  name: 'cr-fix-r23-bc',
  description: 'Round 23, lanes 23b and 23c to their end (lane 23a is parked: Eric dropped order freedom on 11-13); fixer then reviewer per item, each lane gated and landed on r23-staging',
  phases: [
    { title: 'Fix' },
    { title: 'Review' },
    { title: 'Finish' },
  ],
}
const LANES = [
 {
  "lane": "23b",
  "theme": "instances the check accepted and the build refused (lambda.rs, fntyp.rs held_at, settle.rs, data.rs)",
  "earlier": "- construct-lower-merge-01: fixer DONE / reviewer CORRECTED, CORRECTED\n- inst-bound-order-01: XCR / reviewer CORRECTED\n- open-param-let-arg-01: XCR / reviewer CORRECTED\n- inst-bare-union-never-01: fixer DONE / reviewer CORRECTED\n- alias-instance-signature-01: fixer STALE / reviewer CONFIRMED\n- open-instance-signature-01: fixer DONE / reviewer ACCEPTED\n- runtime-bind-fn-union-01: fixer DONE / reviewer CORRECTED\n- trait-dispatch-equal-members-01: fixer DONE / reviewer CORRECTED\n- bound-chain-conjunct-cells-01: fixer DONE / reviewer CORRECTED\n- union-bound-two-takers-01: fixer DONE / reviewer CORRECTED",
  "items": [
   {
    "id": "typedef-return-defaults-01",
    "sev": "bug/medium",
    "note": "This item had two fixers: the first died of an expired login after committing 00769c243 and leaving uncommitted work, which the second (whose report is below) judged and finished. A reviewer started before you and was stopped by the coordinator early on, leaving nothing in the worktree: start the review afresh, and review both fixers' commits.",
    "skipFix": true,
    "fixReport": "status DONE, commit 00769c243 (verified), a2a2044e8, 854e1b93f\n**00769c243 holds, and the uncommitted part was needed, so I finished and committed it; the worktree is clean.**\n\n**00769c243, verified.** The seven CR probes pass `--check` and fail the bind on base-r23; on the lane they are refused at the definition or run. Its nine pins fail in all four modes with `names_definitions` answering true. Census against base-r23 is 0 verdicts, 0 messages over 2963 files. It refuses more than its note said: `-> W<'z>` over `#d = 1` is refused whatever reads it, including `let w: W<i64> = mk(0)` and a call that always passes the label, both of which base-r23 ran.\n\n**Why the uncommitted part belongs (a2a2044e8).** For a binding something writes, the value is a monomorphic copy, and the link `names_definitions` reads dies once the write is checked. So `let v: W<'q> = never(); v <- {cb: |#d = \"q\", ..| ..}; v.cb(7)` and its written-out twins (field place, map, captured write, seq step, `&mut` parameter) still passed the check and failed the bind. `Narrowing::Written` judges the binding's type as it stands at `Bind::check_value`, `Connect` and `ConnectDeref`. I added three pins, one skill case and a small tidy.\n\n**Evidence.**\n- 4188 generated programs: check passes and bind fails 492 times on base-r23, 366 at 00769c243, 0 now.\n- 296 programs that ran on base-r23 are now refused, all by rule (66 already at 00769c243).\n- The 1510 accepted programs print the same under ELAB_AUDIT, NO_SUBST, `--no-fusion` and PAR=force.\n- Ten pins; each of the three sites fails its own pins when put back on `Copy`.\n- Census 0/0 against base-r23 and against 00769c243; graphix-tests lib 19380 pass; regress 581/0/0; typemorph-scan 1500 (seed 131113) 0 flips.\n- guicheck: base 41.23\u201341.34 G, tip 41.23\u201341.37 G.\n\n**Judged myself.** I accepted the stricter rule: a label passed at another type than a written default's is refused even when no call omits it.\n\n**connect-union-defaults-01** stays live with a note (854e1b93f): its four probes are refused at the check, three at a call by a message naming no annotation.\n\nNeeds a soak. Probes are in `/home/eric/ptmp/cr29/scratch/r23/23b/trd2/` (README)."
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
  "earlier": "- bound-holds-own-cell-01: fixer DONE / reviewer CORRECTED\n- nov12a-crash: fixer DONE / reviewer CORRECTED\n- diff-partial-residual-growth-01: fixer DONE / reviewer CORRECTED\n- shallow-any-part-01: fixer DONE / reviewer CORRECTED\n- typedef-import-shadow-01: fixer DONE / reviewer CORRECTED\n- nested-signature-hang-01: fixer DONE / reviewer ACCEPTED\n- alias-bound-cycle-01: fixer DONE / reviewer CORRECTED\n- data-positions-paths-01: fixer DONE / reviewer CORRECTED\n- open-app-commit-trials-01: fixer DONE / reviewer CORRECTED\n- cell-addr-keys-01: fixer DONE / reviewer ACCEPTED",
  "items": [
   {
    "id": "defer-provisional-commit-01",
    "sev": "risk/low",
    "note": "A fixer started on this item before you and was stopped by the coordinator early on; the worktree is clean and it committed nothing. Start afresh."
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
