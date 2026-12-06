export const meta = {
  name: 'cr-fix-r24',
  description: 'Round 24: eight lanes (five Fable, three Opus) fix the 92 CRs left after round 23; fixer then reviewer per item, each lane gated and landed on r24-staging',
  phases: [
    { title: 'Fix' },
    { title: 'Review' },
    { title: 'Finish' },
  ],
}
const LANES = [
 {
  "lane": "24a",
  "model": "fable",
  "theme": "written tests and binds: a select arm whose binds are typed or laid out otherwise than the values it passes (fusion/emit/select.rs, node/pattern.rs, typ/cast.rs)",
  "items": [
   {
    "id": "instance-arm-liveness-01",
    "sev": "bug/high"
   },
   {
    "id": "written-test-bind-kind-01",
    "sev": "bug/high"
   },
   {
    "id": "written-test-rigid-var-01",
    "sev": "bug/high"
   },
   {
    "id": "any-cell-bound-undecided-01",
    "sev": "bug/high"
   },
   {
    "id": "abstract-payload-any-01",
    "sev": "bug/high"
   },
   {
    "id": "written-variable-told-01",
    "sev": "bug/low"
   },
   {
    "id": "written-struct-absent-field-cover-01",
    "sev": "bug/low"
   },
   {
    "id": "told-by-another-part-01",
    "sev": "bug/low"
   }
  ]
 },
 {
  "lane": "24b",
  "model": "fable",
  "theme": "a select over a scrutinee still undecided: the cells its arms bind, what a later write or call gives them, and what reaches each arm (node/select.rs, typ/tvar.rs, compiler/lib.rs)",
  "items": [
   {
    "id": "slice-open-element-later-01",
    "sev": "bug/high"
   },
   {
    "id": "variant-payload-bind-cells-01",
    "sev": "bug/high",
    "ctx": "The CR records an attempt and exactly which pins it broke (rev2.patch): start from why it fired where the union is not the arms' own."
   },
   {
    "id": "select-undecided-union-oom-01",
    "sev": "bug/high",
    "ctx": "A check that runs out of memory: every probe run needs the memory cap and a timeout."
   },
   {
    "id": "payload-bound-arms-split-01",
    "sev": "bug/low"
   },
   {
    "id": "slice-or-arm-cells-01",
    "sev": "bug/low"
   },
   {
    "id": "wildcard-slot-any-part-01",
    "sev": "bug/low"
   },
   {
    "id": "bind-beside-shapes-01",
    "sev": "bug/low"
   },
   {
    "id": "lower-bound-first-member-01",
    "sev": "bug/low",
    "ctx": "Eric ruled on 11-13 (cr-discuss D36, read it): order freedom is dropped and soundness is the bar. A verdict that depends on the order of PARAMETERS, positions or parts is no longer a defect. A pick among a union's members by their POSITION in the union is still one, and its fix is a refusal that names the annotation, never a search or a wait. So first decide which this CR is, on base-r24: if all that is left is 'one parameter order runs, the other is refused', show the order that runs is sound (it agrees fused, --no-fusion, PAR=force and under GRAPHIX_ELAB_AUDIT=1), then delete the CR with `cr rm` in a commit whose message cites D36 and names the pin that holds the refusal (status DONE). If a member is picked by position, or the check accepts what the build refuses, fix it by refusing."
   },
   {
    "id": "lower-view-pool-cover-01",
    "sev": "bug/low"
   },
   {
    "id": "narrow-verdict-dropped-01",
    "sev": "risk/low"
   },
   {
    "id": "held-rewrite-after-steps-01",
    "sev": "bug/low"
   },
   {
    "id": "pattern-union-order-01",
    "sev": "risk/low",
    "ctx": "Eric ruled on 11-13 (cr-discuss D36, read it): order freedom is dropped and soundness is the bar. A verdict that depends on the order of PARAMETERS, positions or parts is no longer a defect. A pick among a union's members by their POSITION in the union is still one, and its fix is a refusal that names the annotation, never a search or a wait. So first decide which this CR is, on base-r24: if all that is left is 'one parameter order runs, the other is refused', show the order that runs is sound (it agrees fused, --no-fusion, PAR=force and under GRAPHIX_ELAB_AUDIT=1), then delete the CR with `cr rm` in a commit whose message cites D36 and names the pin that holds the refusal (status DONE). If a member is picked by position, or the check accepts what the build refuses, fix it by refusing."
   }
  ]
 },
 {
  "lane": "24c",
  "model": "fable",
  "theme": "instances the check accepted and the build refused, and bounds that relate cells wrongly (typ/fntyp.rs, typ/settle.rs, typ/tvar.rs, node/data.rs, node/bind.rs, node/callsite.rs defaults)",
  "items": [
   {
    "id": "bare-cycle-named-bound-01",
    "kind": "xcr",
    "sev": "bug/high"
   },
   {
    "id": "construct-lower-instance-01",
    "sev": "bug/medium"
   },
   {
    "id": "inst-bound-second-conjunct-01",
    "sev": "bug/medium"
   },
   {
    "id": "bound-chain-lower-settle-01",
    "sev": "bug/medium"
   },
   {
    "id": "partial-wrapper-instance-01",
    "sev": "bug/medium"
   },
   {
    "id": "never-under-union-bound-01",
    "sev": "bug/medium"
   },
   {
    "id": "rigid-narrowed-by-callee-bound-01",
    "sev": "bug/medium"
   },
   {
    "id": "bound-union-binds-argument-early-01",
    "sev": "bug/low",
    "ctx": "The call check changed on 11-13 (D36): an argument is met where it is written and an undecided one's pre-unification copy is rejoined before it meets its formal (callsite.rs typecheck_arg, rejoin, Widening::take). Re-run the CR's probes on base-r24 first; the text describes the old order of events."
   },
   {
    "id": "let-annotation-default-instance-01",
    "sev": "bug/medium"
   },
   {
    "id": "default-holds-defaulted-fn-01",
    "sev": "bug/medium"
   },
   {
    "id": "trait-method-return-defaults-01",
    "sev": "bug/medium"
   }
  ]
 },
 {
  "lane": "24d",
  "model": "fable",
  "theme": "which member of a union takes a type: by rule or refused, never by the member's position (typ/contains.rs, typ/setops.rs, node/traits.rs)",
  "items": [
   {
    "id": "undecided-into-two-decided-01",
    "sev": "bug/medium",
    "ctx": "Eric ruled on 11-13 (cr-discuss D36, read it): order freedom is dropped and soundness is the bar. A verdict that depends on the order of PARAMETERS, positions or parts is no longer a defect. A pick among a union's members by their POSITION in the union is still one, and its fix is a refusal that names the annotation, never a search or a wait. So first decide which this CR is, on base-r24: if all that is left is 'one parameter order runs, the other is refused', show the order that runs is sound (it agrees fused, --no-fusion, PAR=force and under GRAPHIX_ELAB_AUDIT=1), then delete the CR with `cr rm` in a commit whose message cites D36 and names the pin that holds the refusal (status DONE). If a member is picked by position, or the check accepts what the build refuses, fix it by refusing."
   },
   {
    "id": "undecided-into-decided-member-01",
    "sev": "bug/medium",
    "ctx": "Eric ruled on 11-13 (cr-discuss D36, read it): order freedom is dropped and soundness is the bar. A verdict that depends on the order of PARAMETERS, positions or parts is no longer a defect. A pick among a union's members by their POSITION in the union is still one, and its fix is a refusal that names the annotation, never a search or a wait. So first decide which this CR is, on base-r24: if all that is left is 'one parameter order runs, the other is refused', show the order that runs is sound (it agrees fused, --no-fusion, PAR=force and under GRAPHIX_ELAB_AUDIT=1), then delete the CR with `cr rm` in a commit whose message cites D36 and names the pin that holds the refusal (status DONE). If a member is picked by position, or the check accepts what the build refuses, fix it by refusing."
   },
   {
    "id": "union-prim-member-whole-01",
    "sev": "bug/medium"
   },
   {
    "id": "union-bound-open-member-order-01",
    "sev": "bug/medium",
    "ctx": "Eric ruled on 11-13 (cr-discuss D36, read it): order freedom is dropped and soundness is the bar. A verdict that depends on the order of PARAMETERS, positions or parts is no longer a defect. A pick among a union's members by their POSITION in the union is still one, and its fix is a refusal that names the annotation, never a search or a wait. So first decide which this CR is, on base-r24: if all that is left is 'one parameter order runs, the other is refused', show the order that runs is sound (it agrees fused, --no-fusion, PAR=force and under GRAPHIX_ELAB_AUDIT=1), then delete the CR with `cr rm` in a commit whose message cites D36 and names the pin that holds the refusal (status DONE). If a member is picked by position, or the check accepts what the build refuses, fix it by refusing."
   },
   {
    "id": "invariant-union-two-solutions-01",
    "sev": "bug/low",
    "ctx": "Eric ruled on 11-13 (cr-discuss D36, read it): order freedom is dropped and soundness is the bar. A verdict that depends on the order of PARAMETERS, positions or parts is no longer a defect. A pick among a union's members by their POSITION in the union is still one, and its fix is a refusal that names the annotation, never a search or a wait. So first decide which this CR is, on base-r24: if all that is left is 'one parameter order runs, the other is refused', show the order that runs is sound (it agrees fused, --no-fusion, PAR=force and under GRAPHIX_ELAB_AUDIT=1), then delete the CR with `cr rm` in a commit whose message cites D36 and names the pin that holds the refusal (status DONE). If a member is picked by position, or the check accepts what the build refuses, fix it by refusing."
   },
   {
    "id": "method-union-member-order-01",
    "sev": "bug/medium",
    "ctx": "Eric ruled on 11-13 (cr-discuss D36, read it): order freedom is dropped and soundness is the bar. A verdict that depends on the order of PARAMETERS, positions or parts is no longer a defect. A pick among a union's members by their POSITION in the union is still one, and its fix is a refusal that names the annotation, never a search or a wait. So first decide which this CR is, on base-r24: if all that is left is 'one parameter order runs, the other is refused', show the order that runs is sound (it agrees fused, --no-fusion, PAR=force and under GRAPHIX_ELAB_AUDIT=1), then delete the CR with `cr rm` in a commit whose message cites D36 and names the pin that holds the refusal (status DONE). If a member is picked by position, or the check accepts what the build refuses, fix it by refusing. A function held at a function type now meets its positions in the order written (FnType::contains_gated), so a method's declared signature decides in that order too."
   },
   {
    "id": "fn-meet-first-member-01",
    "sev": "bug/low",
    "ctx": "Eric ruled on 11-13 (cr-discuss D36, read it): order freedom is dropped and soundness is the bar. A verdict that depends on the order of PARAMETERS, positions or parts is no longer a defect. A pick among a union's members by their POSITION in the union is still one, and its fix is a refusal that names the annotation, never a search or a wait. So first decide which this CR is, on base-r24: if all that is left is 'one parameter order runs, the other is refused', show the order that runs is sound (it agrees fused, --no-fusion, PAR=force and under GRAPHIX_ELAB_AUDIT=1), then delete the CR with `cr rm` in a commit whose message cites D36 and names the pin that holds the refusal (status DONE). If a member is picked by position, or the check accepts what the build refuses, fix it by refusing."
   },
   {
    "id": "select-copies-union-meet-01",
    "sev": "bug/low"
   },
   {
    "id": "read-welds-data-union-01",
    "sev": "bug/low"
   },
   {
    "id": "union-order-forward-link-01",
    "sev": "bug/low",
    "ctx": "Eric ruled on 11-13 (cr-discuss D36, read it): order freedom is dropped and soundness is the bar. A verdict that depends on the order of PARAMETERS, positions or parts is no longer a defect. A pick among a union's members by their POSITION in the union is still one, and its fix is a refusal that names the annotation, never a search or a wait. So first decide which this CR is, on base-r24: if all that is left is 'one parameter order runs, the other is refused', show the order that runs is sound (it agrees fused, --no-fusion, PAR=force and under GRAPHIX_ELAB_AUDIT=1), then delete the CR with `cr rm` in a commit whose message cites D36 and names the pin that holds the refusal (status DONE). If a member is picked by position, or the check accepts what the build refuses, fix it by refusing."
   },
   {
    "id": "set-commit-stale-closure-01",
    "sev": "risk/low",
    "ctx": "Eric ruled on 11-13 (cr-discuss D36, read it): order freedom is dropped and soundness is the bar. A verdict that depends on the order of PARAMETERS, positions or parts is no longer a defect. A pick among a union's members by their POSITION in the union is still one, and its fix is a refusal that names the annotation, never a search or a wait. So first decide which this CR is, on base-r24: if all that is left is 'one parameter order runs, the other is refused', show the order that runs is sound (it agrees fused, --no-fusion, PAR=force and under GRAPHIX_ELAB_AUDIT=1), then delete the CR with `cr rm` in a commit whose message cites D36 and names the pin that holds the refusal (status DONE). If a member is picked by position, or the check accepts what the build refuses, fix it by refusing."
   },
   {
    "id": "impl-heads-share-values-01",
    "sev": "risk/low",
    "ctx": "Eric ruled (c) on 11-13 (cr-discuss D37, the CR's last note): refuse a trait call where the type of its value is a union two of whose members have impls and share a runtime form, as a select arm may not tell such members apart (Type::rep_collision). The refusal names the annotation (give the value one member's type). Impls stay unrestricted; a call on a value of one member's type is unaffected. Census before and after; pin the refusal and its annotated twin; the renamed-typedef probes (tdm-rv/b1r.gx, b2r.gx) must give one verdict."
   }
  ]
 },
 {
  "lane": "24e",
  "model": "fable",
  "theme": "interface and signature matching, dynamic modules and their tables, and two runtime orderings (typ/fntyp.rs sig_bounds, node/module.rs, node/traits.rs, types/env.rs, node/wake.rs, package-sys)",
  "items": [
   {
    "id": "iface-bound-shape-01",
    "sev": "bug/medium",
    "ctx": "Round 23 fixed the first half (71e8e666d, lane 23g: PARTIAL); its fixer left `k4`, the CR's second half, with a note on why. Read the notes before choosing."
   },
   {
    "id": "sig-unpaired-apart-01",
    "sev": "bug/medium"
   },
   {
    "id": "iface-predicate-member-01",
    "sev": "bug/medium"
   },
   {
    "id": "instance-import-tables-01",
    "sev": "bug/medium"
   },
   {
    "id": "typedef-use-below-01",
    "sev": "bug/medium"
   },
   {
    "id": "dynamic-sig-names-at-check-01",
    "sev": "bug/low"
   },
   {
    "id": "dropped-import-tables-01",
    "sev": "bug/low"
   },
   {
    "id": "escaped-fn-dropped-trait-01",
    "sev": "bug/low"
   },
   {
    "id": "retired-body-outside-dispatch-01",
    "sev": "bug/low"
   },
   {
    "id": "exit-cut-cycle-01",
    "sev": "bug/medium"
   },
   {
    "id": "seq-callee-bind-01",
    "sev": "bug/low"
   }
  ]
 },
 {
  "lane": "24f",
  "model": "opus",
  "theme": "cost: walks that take every path, or grow faster than their input (the type walks, fusion's freeze and bind cache, the branch tables)",
  "items": [
   {
    "id": "meet-parts-paths-01",
    "sev": "perf/medium"
   },
   {
    "id": "freeze-recursive-paths-01",
    "sev": "perf/medium"
   },
   {
    "id": "bound-bind-per-definition-01",
    "sev": "perf/medium"
   },
   {
    "id": "cover-distribution-family-cost-01",
    "sev": "perf/medium"
   },
   {
    "id": "take-member-trials-01",
    "sev": "perf/low"
   },
   {
    "id": "slice-arms-member-cost-01",
    "sev": "perf/low"
   },
   {
    "id": "chainbounds-elab-alias-01",
    "sev": "perf/low",
    "ctx": "Round 23 made part of it linear (lane 23g: PARTIAL); the CR's notes say what is left. A measured partial with a note is an acceptable outcome."
   },
   {
    "id": "call-dag-arg-walk-01",
    "sev": "perf/low",
    "ctx": "Round 23 made the check linear (lane 23g: PARTIAL); the build (--expand) and two variants are left, per the notes."
   },
   {
    "id": "rank2-refusal-walk-01",
    "sev": "perf/low"
   },
   {
    "id": "alias-branch-walk-01",
    "sev": "perf/low"
   },
   {
    "id": "print-lookalike-exp-01",
    "sev": "risk/low"
   },
   {
    "id": "nested-bound-alias-01",
    "sev": "risk/low",
    "ctx": "Round 23's fix was reverted by its reviewer: it made --check and fmt exponential on nests of quantified signatures (the note has the probes and the numbers). A fix must be measured on those probes."
   }
  ]
 },
 {
  "lane": "24g",
  "model": "opus",
  "theme": "what a refusal, a printed type, a hover or a diagnostic says: names, remedies and forms (the messages of the check, typ/print.rs, graphix-lsp)",
  "items": [
   {
    "id": "residual-message-tree-01",
    "sev": "bug/medium"
   },
   {
    "id": "display-auto-bound-01",
    "sev": "bug/medium"
   },
   {
    "id": "print-set-renaming-01",
    "sev": "bug/low",
    "ctx": "Round 23: the fixer found the CR's own probe fixed on base, and the reviewer showed the bug still live for generated names (two instances of one inferred generic print alike and merge by text): its note has the probes (s2.gx, s9.gx). That is what is left."
   },
   {
    "id": "one-cell-two-names-01",
    "sev": "readability/low"
   },
   {
    "id": "undecided-member-instance-name-01",
    "sev": "bug/low"
   },
   {
    "id": "let-undecided-members-raw-01",
    "sev": "bug/low"
   },
   {
    "id": "rigid-refusal-unnamed-01",
    "sev": "bug/low"
   },
   {
    "id": "or-name-open-parts-call-01",
    "sev": "bug/low"
   },
   {
    "id": "written-capture-remedy-01",
    "sev": "bug/low"
   },
   {
    "id": "lambda-holder-dead-end-01",
    "sev": "bug/low"
   },
   {
    "id": "name-walk-outer-bound-01",
    "sev": "bug/low"
   },
   {
    "id": "call-result-rigid-name-01",
    "sev": "readability/low"
   },
   {
    "id": "trait-method-value-names-01",
    "sev": "readability/low"
   },
   {
    "id": "lsp-leaf-drops-told-first-01",
    "sev": "readability/low"
   },
   {
    "id": "hover-rec-self-read-header-01",
    "sev": "readability/low"
   }
  ]
 },
 {
  "lane": "24h",
  "model": "opus",
  "theme": "arms the check should find dead or covered, the second check of an instance (NO_SUBST), and tests that can fail for the wrong reason",
  "items": [
   {
    "id": "slice-element-dead-arm-01",
    "sev": "bug/low"
   },
   {
    "id": "variant-tuple-payload-dead-01",
    "sev": "bug/low"
   },
   {
    "id": "slice-position-other-member-01",
    "sev": "bug/low"
   },
   {
    "id": "diff-product-held-01",
    "sev": "bug/low"
   },
   {
    "id": "nosubst-returned-default-01",
    "sev": "risk/low",
    "ctx": "GRAPHIX_NO_SUBST=1 is a debug A/B (instances check again); the shipped mode substitutes. If the shipped mode is right and only NO_SUBST disagrees, make the second check agree where the fix is local and small; otherwise `cr note` what you measured and leave the CR (status PARTIAL). Do not change what the shipped mode accepts for the sake of NO_SUBST."
   },
   {
    "id": "nosubst-bound-fn-enclosing-01",
    "sev": "bug/low",
    "ctx": "GRAPHIX_NO_SUBST=1 is a debug A/B (instances check again); the shipped mode substitutes. If the shipped mode is right and only NO_SUBST disagrees, make the second check agree where the fix is local and small; otherwise `cr note` what you measured and leave the CR (status PARTIAL). Do not change what the shipped mode accepts for the sake of NO_SUBST."
   },
   {
    "id": "union-nosubst-order-01",
    "sev": "risk/low",
    "ctx": "GRAPHIX_NO_SUBST=1 is a debug A/B (instances check again); the shipped mode substitutes. If the shipped mode is right and only NO_SUBST disagrees, make the second check agree where the fix is local and small; otherwise `cr note` what you measured and leave the CR (status PARTIAL). Do not change what the shipped mode accepts for the sake of NO_SUBST. Its probe b2.gx is refused at the check since the ordered call rule (11-13); re-run every probe on base-r24 first."
   },
   {
    "id": "handle-order-oracle-01",
    "sev": "bug/low"
   },
   {
    "id": "impls-read-unpinned-01",
    "sev": "test-gap/low"
   },
   {
    "id": "test-local-wall-deadlines-01",
    "sev": "risk/low"
   },
   {
    "id": "seq-io-timer-race-01",
    "sev": "test-gap/low"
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
  `Read /home/eric/ptmp/cr29/briefs/common24.md first and follow it. Your role: ${role}. Your lane: ${L} (worktree /home/eric/proj/graphix-lanes/lane${L}, branch r24-${L.slice(2)}). cd there before anything else.`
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
    const before = done ? `\n\nEarlier in this lane (their commits are under yours; their reports are in ~/ptmp/cr29/r24/log.md):\n${done}` : ''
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
