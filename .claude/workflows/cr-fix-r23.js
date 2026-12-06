export const meta = {
  name: 'cr-fix-r23',
  description: 'Round 23: eight lanes (five Fable, three Opus) fix every live CR; fixer then reviewer per item, each lane gated and landed on r23-staging',
  phases: [
    { title: 'Fix' },
    { title: 'Review' },
    { title: 'Finish' },
  ],
}
const LANES = [
 {
  "lane": "23a",
  "model": "fable",
  "theme": "argument placement that follows the order of parameters (callsite.rs Widening, contains.rs union members)",
  "items": [
   {
    "id": "choice-widen-order-01",
    "lenses": [
     "Soundness and order: rerun the differential (~/ptmp/cr29/scratch/r21/21t/rev/h2.py and h1.py: 4,000 generated families, each call with its parameters in every order). No family's verdict or decided type may depend on the order, nothing unsound may be newly accepted, and the only calls newly refused are the ones the ruling names.",
     "The census (stdlib, book, netidx: nothing newly refused), typemorph-scan, the checker's cost (guicheck), GRAPHIX_NO_SUBST=1 on the pins, and the docs (design/tvar_constraints.md, the skill's generics.md)."
    ],
    "ctx": "Eric ruled (a) on 11-12: the CR's last note states the rule. Build it as one order-free placement in `Widening`, not as cases. It needs the differential (h2.py: 76 of 4,000 families depend on order on base-r23; the target is none) and a census. `f([n], 1, null)` becomes refused in every order: pin it and its annotated twin.",
    "sev": "bug/low"
   },
   {
    "id": "choice-within-arg-order-01",
    "ctx": "Lane 23a's first item built Eric's order-free placement rule (D32 follow-up (a)). Run this CR's probes on your lane's build before anything else: the rule may have closed it (then `cr x` with a note naming the pin that covers it) or changed what it shows.",
    "sev": "bug/low"
   },
   {
    "id": "widen-within-arg-order-01",
    "ctx": "Lane 23a's first item built Eric's order-free placement rule (D32 follow-up (a)). Run this CR's probes on your lane's build before anything else: the rule may have closed it (then `cr x` with a note naming the pin that covers it) or changed what it shows.",
    "sev": "bug/low"
   },
   {
    "id": "literal-element-open-copy-01",
    "ctx": "Lane 23a's first item built Eric's order-free placement rule (D32 follow-up (a)). Run this CR's probes on your lane's build before anything else: the rule may have closed it (then `cr x` with a note naming the pin that covers it) or changed what it shows.",
    "sev": "bug/low"
   },
   {
    "id": "wrapper-widen-order-01",
    "ctx": "Lane 23a's first item built Eric's order-free placement rule (D32 follow-up (a)). Run this CR's probes on your lane's build before anything else: the rule may have closed it (then `cr x` with a note naming the pin that covers it) or changed what it shows.",
    "sev": "bug/low"
   },
   {
    "id": "bound-variable-arg-order-01",
    "ctx": "Lane 23a's first item built Eric's order-free placement rule (D32 follow-up (a)). Run this CR's probes on your lane's build before anything else: the rule may have closed it (then `cr x` with a note naming the pin that covers it) or changed what it shows.",
    "sev": "bug/low"
   },
   {
    "id": "met-default-order-verdict-01",
    "ctx": "Lane 23a's first item built Eric's order-free placement rule (D32 follow-up (a)). Run this CR's probes on your lane's build before anything else: the rule may have closed it (then `cr x` with a note naming the pin that covers it) or changed what it shows.",
    "sev": "bug/low"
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
  "model": "fable",
  "theme": "instances the check accepted and the build refused (lambda.rs, fntyp.rs held_at, settle.rs, data.rs)",
  "items": [
   {
    "id": "construct-lower-merge-01",
    "lenses": [
     "Soundness: what the merged cell accepts and refuses, the select form and the write forms, GRAPHIX_NO_SUBST=1, a program that decides the two cells differently after the settle (it must be a clean refusal or one widened cell, never a wrong value at run time).",
     "The census, typemorph-scan (0 flips), guicheck, and whether `FnType::check_contains_ordered` (the last attempt in `held_at`) is still needed by any pin once the cells merge: if none, it goes."
    ],
    "ctx": "Eric ruled (a) on 11-12: merge the cells (the CR's last note). The place is `settle.rs::witness`. Probes ~/ptmp/cr29/scratch/nov11b/{m1,p3,s5}.gx and c/d5.gx; p3.gx (the select form) passes --check and fails the build on base-r23.",
    "sev": "bug/medium"
   },
   {
    "id": "inst-bound-order-01",
    "kind": "xcr",
    "sev": "bug/medium"
   },
   {
    "id": "open-param-let-arg-01",
    "kind": "xcr",
    "sev": "bug/high"
   },
   {
    "id": "inst-bare-union-never-01",
    "sev": "bug/medium"
   },
   {
    "id": "alias-instance-signature-01",
    "sev": "bug/medium"
   },
   {
    "id": "open-instance-signature-01",
    "sev": "bug/medium"
   },
   {
    "id": "runtime-bind-fn-union-01",
    "sev": "bug/medium"
   },
   {
    "id": "trait-dispatch-equal-members-01",
    "sev": "bug/medium"
   },
   {
    "id": "bound-chain-conjunct-cells-01",
    "sev": "bug/medium"
   },
   {
    "id": "union-bound-two-takers-01",
    "sev": "bug/medium"
   },
   {
    "id": "typedef-return-defaults-01",
    "sev": "bug/medium"
   },
   {
    "id": "connect-union-defaults-01",
    "sev": "bug/medium"
   }
  ]
 },
 {
  "lane": "23c",
  "model": "fable",
  "theme": "checks that do not return or cost without bound, and one soundness hole (contains.rs, setops.rs, cast.rs, settle.rs)",
  "items": [
   {
    "id": "bound-holds-own-cell-01",
    "ctx": "Since round 21 more programs reach it (a call main once refused now takes memory until killed under --check). Every probe run needs the memory cap and a timeout.",
    "sev": "bug/high"
   },
   {
    "kind": "task",
    "id": "nov12a-crash",
    "title": "soak finding: a typemorph child aborts (SIGABRT), and the check of the same program does not finish",
    "ctx": "Files: /home/eric/proj/graphix/fuzz/pending-triage/nov12a/README.md and /home/eric/proj/graphix/fuzz/pending-triage/nov12a/aieka/crash_000000.gx (a multi-module bundle; `gxf 23c typemorph <file>` and `gxf 23c check <file>` replay it, under `timeout -s KILL`). First find what aborts (the child's stderr; a stack overflow, an allocation failure and a failed debug assertion all end in SIGABRT) and whether the check that does not finish is the same cause; minimize (`gxf 23c minimize`); then tell whether it is one of this lane's CRs (bound-holds-own-cell-01, diff-partial-residual-growth-01) or new. Older binaries to tell a regression from an old bug: ~/tmp/cr29/base-r21/, ~/tmp/cr29/base-r22/ (their graphix and graphix-fuzz)."
   },
   {
    "id": "diff-partial-residual-growth-01",
    "sev": "bug/high"
   },
   {
    "id": "shallow-any-part-01",
    "sev": "bug/high"
   },
   {
    "id": "typedef-import-shadow-01",
    "sev": "bug/medium"
   },
   {
    "id": "nested-signature-hang-01",
    "sev": "bug/medium"
   },
   {
    "id": "alias-bound-cycle-01",
    "sev": "risk/low"
   },
   {
    "id": "data-positions-paths-01",
    "sev": "perf/medium"
   },
   {
    "id": "open-app-commit-trials-01",
    "ctx": "Six notes: earlier rounds tried and stopped. Read them all before choosing an approach; a measured partial with a note is an acceptable outcome.",
    "sev": "perf/low"
   },
   {
    "id": "cell-addr-keys-01",
    "sev": "risk/low"
   },
   {
    "id": "defer-provisional-commit-01",
    "sev": "risk/low"
   }
  ]
 },
 {
  "lane": "23d",
  "model": "fable",
  "theme": "select coverage and patterns (select.rs, pattern.rs, tvar.rs)",
  "items": [
   {
    "id": "slice-arm-bind-bottom-panic-01",
    "sev": "bug/high"
   },
   {
    "id": "variant-slice-coverage-01",
    "sev": "bug/medium"
   },
   {
    "id": "slice-tuple-bind-cells-01",
    "sev": "bug/low"
   },
   {
    "id": "slice-footprint-tag-01",
    "sev": "bug/low"
   },
   {
    "id": "rigid-lower-bound-01",
    "sev": "bug/low"
   },
   {
    "id": "lower-view-reach-01",
    "sev": "bug/low"
   },
   {
    "id": "names-arm-fn-union-01",
    "sev": "bug/low"
   },
   {
    "id": "or-bind-fn-meet-01",
    "sev": "bug/low"
   },
   {
    "id": "undecided-member-raw-cell-01",
    "sev": "bug/low"
   },
   {
    "id": "slice-arms-check-cost-01",
    "sev": "perf/medium"
   },
   {
    "id": "any-walk-cell-pairs-01",
    "sev": "perf/low"
   }
  ]
 },
 {
  "lane": "23e",
  "model": "fable",
  "theme": "the runtime: engines, seq, wakes, modules, parallel evaluation",
  "items": [
   {
    "kind": "task",
    "id": "nov12a-image-handles",
    "title": "soak finding: writing the program image changes which stream handle pairs with which value",
    "ctx": "Files: /home/eric/proj/graphix/fuzz/pending-triage/nov12a/README.md and /home/eric/proj/graphix/fuzz/pending-triage/nov12a/ryouko/divergence_000000.gx (`gxf 23e check <file>` replays it). Decide which it is: the program's handles are made in another order when the image is written (a real difference a program can see through a map's key order), or the fuzzer's printing of handles (`&handle0`..) names them by an order that is not the program's. Fix the one that is wrong; a map keyed by handles must come out the same cold, warm and uncached."
   },
   {
    "id": "fork-group-deref-01",
    "kind": "xcr",
    "sev": "bug/high"
   },
   {
    "id": "nested-seq-rerun-01",
    "sev": "bug/medium"
   },
   {
    "id": "qop-wake-bottom-01",
    "ctx": "Written before bind-driven bodies (see the brief, What changed): check first whether it still means anything on base-r23.",
    "sev": "bug/low"
   },
   {
    "id": "passed-raise-stands-01",
    "ctx": "Written before bind-driven bodies (see the brief, What changed): check first whether it still means anything on base-r23.",
    "sev": "risk/low"
   },
   {
    "id": "wake-outside-regions-01",
    "ctx": "Written before bind-driven bodies (see the brief, What changed): check first whether it still means anything on base-r23. It cites design/wake_catchup.md, which is deleted: under \"a wake fires nothing for anyone\" the three approximations it names may have nothing left to decide.",
    "sev": "risk/medium"
   },
   {
    "id": "seq-catchup-02",
    "sev": "test-gap/low"
   },
   {
    "id": "guard-bind-stand-mark-01",
    "ctx": "Written before bind-driven bodies (see the brief, What changed): check first whether it still means anything on base-r23.",
    "sev": "perf/low"
   },
   {
    "id": "first-call-word-storage-01",
    "sev": "dead/low"
   },
   {
    "id": "bound-bind-policy-01",
    "ctx": "Seven notes. It waited on D30 (a fire tracker in kernels), which bind-driven bodies superseded: a kernel now needs no selection state. Re-read it against the tree as it is; say plainly if it is still not buildable and why.",
    "sev": "perf/low"
   },
   {
    "id": "retired-body-trait-dispatch-01",
    "sev": "bug/medium"
   },
   {
    "id": "deleted-module-impl-leak-01",
    "sev": "bug/medium"
   },
   {
    "kind": "task",
    "id": "firing-rule-pins",
    "title": "pins for the firing rule as restated on 11-12",
    "ctx": "Eric ruled the rule in design/organic_firing.md (The rule): every value is bottom before its program's first cycle, a value that leaves bottom fires, a body that does not run misses what fires meanwhile; behaviour is as built. Turn the probes ~/ptmp/cr29/scratch/init/{z1,r1,r4,r5,r6,r8,r9}.gx (each ran as its row of the table says, both engines) into `run!` fixtures in stdlib/graphix-tests/src/lang/ (beside organic_deltas.rs or in it), one per row: a top-level constant and `x <- 1` act once at start; `10 / y` fires when `y` leaves zero; an arm selected in the first cycle fires its calls; a call on a standing value in an arm entered later never fires, and its sampled twin does; an arm that wakes after its capture arrived is quiet; a callee activated later is quiet; a constant write in a seq step writes at each run; `clock ~ n + 1` steps only on a tick. No code change is expected: if a row does not hold, that is a finding (a CR), not something to make pass."
   }
  ]
 },
 {
  "lane": "23f",
  "model": "opus",
  "theme": "the checker's cost in graphix-types",
  "items": [
   {
    "id": "trait-method-dup-01",
    "sev": "perf/low"
   },
   {
    "id": "one-type-search-cost-01",
    "sev": "perf/low"
   },
   {
    "id": "brief-union-unbounded-01",
    "sev": "perf/medium"
   },
   {
    "id": "rank2-open-nest-01",
    "sev": "perf/low"
   },
   {
    "id": "matching-type-probe-walks-01",
    "sev": "perf/low"
   },
   {
    "id": "chainbounds-valued-trait-01",
    "sev": "perf/low"
   },
   {
    "id": "identical-linked-chain-01",
    "sev": "perf/low"
   },
   {
    "id": "tcell-place-bytes-01",
    "sev": "perf/low"
   },
   {
    "id": "defer-index-rebuild-01",
    "sev": "perf/low"
   },
   {
    "id": "nested-bound-alias-01",
    "sev": "risk/low"
   },
   {
    "id": "nested-quantifier-capture-01",
    "sev": "bug/low"
   }
  ]
 },
 {
  "lane": "23g",
  "model": "opus",
  "theme": "tests under load, the stdlib, the compiler's cost, fusion, interfaces",
  "items": [
   {
    "id": "repl-idle-ctrl-c-race-01",
    "sev": "test-gap/low"
   },
   {
    "id": "db-long-lists-wall-deadline-01",
    "sev": "bug/medium"
   },
   {
    "id": "abandoned-request-unmarked-01",
    "sev": "bug/low"
   },
   {
    "id": "alias-table-rebuild-01",
    "sev": "perf/low"
   },
   {
    "id": "call-dag-arg-walk-01",
    "sev": "perf/low"
   },
   {
    "id": "chainbounds-elab-alias-01",
    "sev": "perf/low"
   },
   {
    "id": "call-param-dag-exp-01",
    "sev": "perf/medium"
   },
   {
    "id": "fusion-primitive-union-dag-01",
    "sev": "perf/medium"
   },
   {
    "id": "written-alias-test-defuses-01",
    "sev": "perf/low"
   },
   {
    "id": "narrowed-guard-structure-defuses-01",
    "sev": "perf/low"
   },
   {
    "id": "freeze-ctor-cell-hole-01",
    "sev": "risk/low"
   },
   {
    "id": "iface-same-name-01",
    "sev": "bug/low"
   },
   {
    "id": "iface-bound-shape-01",
    "sev": "bug/medium"
   },
   {
    "id": "read-copies-ref-01",
    "sev": "risk/low"
   }
  ]
 },
 {
  "lane": "23h",
  "model": "opus",
  "theme": "messages, printing, the language server, traits",
  "items": [
   {
    "id": "unused-param-message-order-01",
    "sev": "bug/low"
   },
   {
    "id": "print-set-renaming-01",
    "sev": "bug/low"
   },
   {
    "id": "rec-self-read-header-01",
    "sev": "readability/low"
   },
   {
    "id": "hover-instance-header-01",
    "sev": "readability/low"
   },
   {
    "id": "printed-name-message-scope-01",
    "sev": "readability/low"
   },
   {
    "id": "module-open-instance-msg-01",
    "sev": "readability/low"
   },
   {
    "id": "val-call-result-remedy-01",
    "sev": "bug/low"
   },
   {
    "id": "bound-typedef-read-01",
    "sev": "bug/low"
   },
   {
    "id": "impl-self-dynamic-sig-01",
    "sev": "bug/low"
   },
   {
    "id": "let-rec-union-result-01",
    "sev": "bug/low"
   },
   {
    "id": "method-bound-callback-result-01",
    "sev": "bug/medium"
   },
   {
    "id": "default-param-at-self-bound-01",
    "sev": "bug/medium"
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
  const m = lane.model === 'opus' ? { model: 'opus' } : {}
  const results = []
  for (const it of lane.items) {
    const ctx = it.ctx ? `\n\nWhat the coordinator adds (a guide, not a ruling; the code wins, and where it names a ruling of Eric's, read that item in ~/ptmp/cr-discuss.md in full):\n${it.ctx}` : ''
    const done = results.map(r => `- ${r.id}: ${r.kind === 'xcr' ? 'reviewed' : 'fixer ' + st(r.fixer)}${r.reviewers.length ? ' / ' + r.reviewers.map(st).join(', ') : ''}`).join('\n')
    const before = done ? `\n\nEarlier in this lane (their commits are under yours; their reports are in ~/ptmp/cr29/r23/log.md):\n${done}` : ''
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
