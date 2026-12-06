export const meta = {
  name: 'cr-fix-r25',
  description: 'Round 25: eight lanes fix the 124 CRs left after round 24 (two Opus lanes for the high ones, six Sonnet lanes for the rest, all at high effort); fixer then reviewer per item, each lane gated and landed on r25-staging',
  phases: [
    { title: 'Fix' },
    { title: 'Review' },
    { title: 'Finish' },
  ],
}
const LANES = [
 {
  "lane": "25a",
  "model": "opus",
  "theme": "written tests and abstract patterns whose binds are typed or laid out otherwise than the values that reach them, and fused code that reads such a value (node/pattern.rs, fusion/emit/select.rs, fusion/emit/loops.rs, typ/setops.rs)",
  "items": [
   {
    "id": "written-variable-twice-open-01",
    "sev": "bug/high"
   },
   {
    "id": "written-own-variable-member-layout-01",
    "sev": "bug/high"
   },
   {
    "id": "abstract-invariant-over-any-01",
    "sev": "bug/high"
   },
   {
    "id": "abstract-slice-rest-instance-01",
    "sev": "bug/high"
   },
   {
    "id": "diff-collection-open-cells-01",
    "sev": "bug/high"
   },
   {
    "id": "hof-union-source-bottom-abort-01",
    "sev": "bug/high"
   }
  ]
 },
 {
  "lane": "25b",
  "model": "opus",
  "theme": "a bind typed without what reaches its arm, a coverage hole, a wake the fused build gets wrong, and a settle that is quadratic (node/select.rs, typ/tvar.rs, node/bind.rs, typ/settle.rs)",
  "items": [
   {
    "id": "bind-beside-literal-types-01",
    "sev": "bug/high"
   },
   {
    "id": "payload-bind-beside-literal-01",
    "sev": "bug/high"
   },
   {
    "id": "referent-bind-other-member-01",
    "sev": "bug/high"
   },
   {
    "id": "slice-element-union-hole-01",
    "sev": "bug/high"
   },
   {
    "id": "wake-mut-referent-fused-01",
    "sev": "bug/high",
    "ctx": "A soak finding: follow the brief's TASK rules as well (pin the minimized program in graphix-fuzz/findings/<name>-nov2026/, bless the manifests, regress clean). The node-walk's answer is the intended one (design/sleep_and_wake.md: a binding something writes keeps the value it holds at a wake)."
   },
   {
    "id": "waiting-chain-settle-quadratic-01",
    "sev": "perf/high",
    "ctx": "A cost item: pin it by a count a test can assert or by a probe's instructions before and after (perf stat -e instructions:u), reported. A measured partial with a note is an acceptable outcome."
   }
  ]
 },
 {
  "lane": "25c",
  "model": "sonnet",
  "theme": "select: arms the check should find dead or covered, the cells arms bind, written tests (node/select.rs, node/pattern.rs)",
  "items": [
   {
    "id": "bottom-test-over-variable-01",
    "sev": "bug/medium"
   },
   {
    "id": "rec-instance-arm-cells-01",
    "sev": "bug/medium"
   },
   {
    "id": "written-variable-settle-first-01",
    "sev": "bug/low"
   },
   {
    "id": "written-variable-dead-arm-01",
    "sev": "bug/low"
   },
   {
    "id": "written-literal-narrowing-01",
    "sev": "structure/low"
   },
   {
    "id": "unwritten-rigid-name-01",
    "sev": "bug/low"
   },
   {
    "id": "slice-element-literal-dead-arm-01",
    "sev": "bug/low"
   },
   {
    "id": "or-slice-name-union-01",
    "sev": "bug/low"
   },
   {
    "id": "literal-arm-subsumed-dead-01",
    "sev": "bug/low"
   },
   {
    "id": "wildcard-slot-any-part-01",
    "sev": "bug/low",
    "ctx": "Round 24's fix was reverted by its reviewer; the CR's note says why. Start from that note, and from what any-cell-bound-undecided-01 (Type::close_over_any) changed since."
   },
   {
    "id": "cover-bind-part-order-01",
    "sev": "bug/low",
    "ctx": "D36 (cr-discuss, read it): a verdict that depends on the order of PARAMETERS, positions or parts is no defect; a pick among a union's members by their POSITION in the union is one, and its fix is a refusal naming the annotation, never a search or a wait. First decide which this CR is on base-r25. If all that is left is 'one order runs, the other is refused', show the order that runs is sound (it agrees fused, --no-fusion, GRAPHIX_PAR=force and under GRAPHIX_ELAB_AUDIT=1), then delete the CR with `cr rm` in a commit citing D36 and naming the pin that holds the refusal (status DONE)."
   },
   {
    "id": "outer-cells-take-arm-cells-01",
    "sev": "bug/low"
   },
   {
    "id": "product-member-residual-01",
    "sev": "bug/low"
   },
   {
    "id": "bool-beside-collection-cover-01",
    "sev": "bug/low"
   },
   {
    "id": "two-composite-position-dead-01",
    "sev": "bug/low"
   },
   {
    "id": "referent-pool-exhaust-01",
    "sev": "bug/low"
   },
   {
    "id": "nosubst-ruled-out-arm-bind-01",
    "sev": "bug/low",
    "ctx": "GRAPHIX_NO_SUBST=1 is a debug A/B; the shipped mode substitutes. If the shipped mode is right and only NO_SUBST disagrees, make the second check agree where the fix is local and small; otherwise `cr note` what you measured and leave the CR (status PARTIAL). Do not change what the shipped mode accepts."
   },
   {
    "id": "select-refusal-cells-nondeterministic-01",
    "sev": "bug/low"
   },
   {
    "id": "standing-by-tests-together-01",
    "sev": "bug/low"
   },
   {
    "id": "tuple-arms-settle-cost-01",
    "sev": "perf/low",
    "ctx": "A cost item: pin it by a count a test can assert or by a probe's instructions before and after (perf stat -e instructions:u), reported. A measured partial with a note is an acceptable outcome."
   }
  ]
 },
 {
  "lane": "25d",
  "model": "sonnet",
  "theme": "the check of a call: defaults, returned defaults, widening under bounds, and an instance's types (node/callsite.rs, node/lambda.rs)",
  "items": [
   {
    "id": "default-typedef-union-bind-01",
    "sev": "bug/medium"
   },
   {
    "id": "default-call-result-open-01",
    "sev": "bug/medium"
   },
   {
    "id": "returned-default-raise-01",
    "sev": "bug/medium"
   },
   {
    "id": "trait-call-omitted-default-01",
    "sev": "bug/medium"
   },
   {
    "id": "repl-returned-default-bind-01",
    "sev": "bug/medium"
   },
   {
    "id": "repl-returned-default-open-01",
    "sev": "bug/low"
   },
   {
    "id": "unwidenable-bound-callback-01",
    "sev": "bug/medium"
   },
   {
    "id": "bound-held-variable-widens-01",
    "sev": "bug/medium"
   },
   {
    "id": "bound-var-no-widen-01",
    "sev": "bug/low",
    "ctx": "The CR says the rule is not decided, and cr-discuss D39 (open) waits on it. Do not pick the rule: measure both options the CR names (what each newly accepts and refuses over a generated corpus and the census), note it, `cr readdress` it to eric (status BLOCKED)."
   },
   {
    "id": "chooser-result-fns-no-call-01",
    "sev": "bug/low"
   },
   {
    "id": "reload-same-fn-impl-01",
    "sev": "bug/low"
   },
   {
    "id": "annotation-names-sibling-lambdas-01",
    "sev": "risk/low"
   },
   {
    "id": "nosubst-unify-back-self-union-01",
    "sev": "risk/low",
    "ctx": "GRAPHIX_NO_SUBST=1 is a debug A/B; the shipped mode substitutes. If the shipped mode is right and only NO_SUBST disagrees, make the second check agree where the fix is local and small; otherwise `cr note` what you measured and leave the CR (status PARTIAL). Do not change what the shipped mode accepts."
   },
   {
    "id": "instance-born-type-unchecked-01",
    "sev": "risk/medium"
   },
   {
    "id": "def-site-settle-after-calls-01",
    "sev": "bug/medium"
   },
   {
    "id": "nosubst-bound-upcast-01",
    "sev": "risk/low",
    "ctx": "GRAPHIX_NO_SUBST=1 is a debug A/B; the shipped mode substitutes. If the shipped mode is right and only NO_SUBST disagrees, make the second check agree where the fix is local and small; otherwise `cr note` what you measured and leave the CR (status PARTIAL). Do not change what the shipped mode accepts."
   },
   {
    "id": "hidden-default-walk-growth-01",
    "sev": "perf/low",
    "ctx": "A cost item: pin it by a count a test can assert or by a probe's instructions before and after (perf stat -e instructions:u), reported. A measured partial with a note is an acceptable outcome."
   },
   {
    "id": "carries-typedef-chain-01",
    "sev": "perf/low",
    "ctx": "A cost item: pin it by a count a test can assert or by a probe's instructions before and after (perf stat -e instructions:u), reported. A measured partial with a note is an acceptable outcome."
   }
  ]
 },
 {
  "lane": "25e",
  "model": "sonnet",
  "theme": "the type relation: which member of a union takes a type, lower bounds, meets and trials (typ/contains.rs, typ/setops.rs, typ/settle.rs, typ/cast.rs, typ/matches.rs)",
  "items": [
   {
    "id": "lower-bound-refuses-narrower-01",
    "sev": "bug/medium"
   },
   {
    "id": "value-members-one-cell-order-01",
    "sev": "bug/medium",
    "ctx": "D36 (cr-discuss, read it): a verdict that depends on the order of PARAMETERS, positions or parts is no defect; a pick among a union's members by their POSITION in the union is one, and its fix is a refusal naming the annotation, never a search or a wait. First decide which this CR is on base-r25. If all that is left is 'one order runs, the other is refused', show the order that runs is sound (it agrees fused, --no-fusion, GRAPHIX_PAR=force and under GRAPHIX_ELAB_AUDIT=1), then delete the CR with `cr rm` in a commit citing D36 and naming the pin that holds the refusal (status DONE)."
   },
   {
    "id": "union-prim-member-whole-01",
    "sev": "bug/medium",
    "ctx": "Round 24 built a fix (a member taken a part at a time) and the coordinator took it out: read the CR's last note and ~/ptmp/cr29/r24/prim-split-wider-later-01.txt first; the removed work is on branch r24-d-split (git show ce7305c51, e3de250c2). A fix lands only if deep_nesting's chain tests keep their budgets and the named and written-out spellings agree. If that is beyond your run, add what you learn as a note (status PARTIAL); do not re-land the removed fix as it was."
   },
   {
    "id": "invariant-union-two-solutions-01",
    "sev": "bug/low",
    "ctx": "Round 24 closed this on top of union-prim-member-whole-01's fix, which was then taken out (the CR's last note). It is the item before yours in this lane: if that fix did not land, this stands (status BLOCKED, with a note only if you learned something new). D36 (cr-discuss, read it): a verdict that depends on the order of PARAMETERS, positions or parts is no defect; a pick among a union's members by their POSITION in the union is one, and its fix is a refusal naming the annotation, never a search or a wait. First decide which this CR is on base-r25. If all that is left is 'one order runs, the other is refused', show the order that runs is sound (it agrees fused, --no-fusion, GRAPHIX_PAR=force and under GRAPHIX_ELAB_AUDIT=1), then delete the CR with `cr rm` in a commit citing D36 and naming the pin that holds the refusal (status DONE)."
   },
   {
    "id": "conjunct-lower-cycle-settle-01",
    "sev": "bug/medium"
   },
   {
    "id": "bound-part-merges-declared-01",
    "sev": "bug/low"
   },
   {
    "id": "union-member-renaming-order-01",
    "sev": "bug/low",
    "ctx": "D36 (cr-discuss, read it): a verdict that depends on the order of PARAMETERS, positions or parts is no defect; a pick among a union's members by their POSITION in the union is one, and its fix is a refusal naming the annotation, never a search or a wait. First decide which this CR is on base-r25. If all that is left is 'one order runs, the other is refused', show the order that runs is sound (it agrees fused, --no-fusion, GRAPHIX_PAR=force and under GRAPHIX_ELAB_AUDIT=1), then delete the CR with `cr rm` in a commit citing D36 and naming the pin that holds the refusal (status DONE)."
   },
   {
    "id": "trial-undecided-first-member-01",
    "sev": "risk/low",
    "ctx": "D36 (cr-discuss, read it): a verdict that depends on the order of PARAMETERS, positions or parts is no defect; a pick among a union's members by their POSITION in the union is one, and its fix is a refusal naming the annotation, never a search or a wait. First decide which this CR is on base-r25. If all that is left is 'one order runs, the other is refused', show the order that runs is sound (it agrees fused, --no-fusion, GRAPHIX_PAR=force and under GRAPHIX_ELAB_AUDIT=1), then delete the CR with `cr rm` in a commit citing D36 and naming the pin that holds the refusal (status DONE)."
   },
   {
    "id": "union-nosubst-order-01",
    "sev": "risk/low",
    "ctx": "GRAPHIX_NO_SUBST=1 is a debug A/B; the shipped mode substitutes. If the shipped mode is right and only NO_SUBST disagrees, make the second check agree where the fix is local and small; otherwise `cr note` what you measured and leave the CR (status PARTIAL). Do not change what the shipped mode accepts."
   },
   {
    "id": "twin-bound-union-meet-01",
    "sev": "bug/low"
   },
   {
    "id": "alternative-union-members-pair-01",
    "sev": "bug/low"
   },
   {
    "id": "shares-value-recursive-pair-01",
    "sev": "bug/low"
   },
   {
    "id": "open-bound-collision-dropped-01",
    "sev": "risk/low"
   },
   {
    "id": "dispatch-told-by-another-part-01",
    "sev": "bug/low"
   },
   {
    "id": "chainbounds-array-valued-01",
    "sev": "perf/medium",
    "ctx": "A cost item: pin it by a count a test can assert or by a probe's instructions before and after (perf stat -e instructions:u), reported. A measured partial with a note is an acceptable outcome."
   },
   {
    "id": "meet-memo-writes-01",
    "sev": "perf/medium",
    "ctx": "A cost item: pin it by a count a test can assert or by a probe's instructions before and after (perf stat -e instructions:u), reported. A measured partial with a note is an acceptable outcome."
   },
   {
    "id": "take-member-trials-01",
    "sev": "perf/low",
    "ctx": "A cost item: pin it by a count a test can assert or by a probe's instructions before and after (perf stat -e instructions:u), reported. A measured partial with a note is an acceptable outcome."
   },
   {
    "id": "trial-chose-redundant-01",
    "sev": "perf/low",
    "ctx": "A cost item: pin it by a count a test can assert or by a probe's instructions before and after (perf stat -e instructions:u), reported. A measured partial with a note is an acceptable outcome."
   }
  ]
 },
 {
  "lane": "25f",
  "model": "sonnet",
  "theme": "signatures, bounds and named types: what an interface, an instance, a bound or a typedef holds, and errors raised through open members (typ/fntyp.rs, typ/mod.rs, typ/tvar.rs, types/env.rs, node/bind.rs, node/error.rs, node/data.rs, node/traits.rs)",
  "items": [
   {
    "id": "iface-bound-shape-01",
    "sev": "bug/medium",
    "ctx": "A written, pinned patch is held back: ~/ptmp/cr29/scratch/r24/24e/iface-bound-shape-01/k4-drop.patch. Both holes it waited on are closed on base-r25 (the CR's last notes). Apply it, re-run its tables (k4 k5 u1n must check and run; u1 y6 z1 must be refused), and land it with its pins if they hold."
   },
   {
    "id": "named-bound-param-unheld-01",
    "sev": "bug/medium"
   },
   {
    "id": "fn-typedef-unjudged-01",
    "sev": "bug/medium"
   },
   {
    "id": "union-self-in-returned-fn-param-01",
    "sev": "bug/medium"
   },
   {
    "id": "fn-cell-over-any-01",
    "sev": "bug/medium"
   },
   {
    "id": "let-partial-open-bind-01",
    "sev": "bug/medium"
   },
   {
    "id": "strip-open-union-member-01",
    "sev": "bug/medium"
   },
   {
    "id": "qop-open-member-errors-01",
    "sev": "bug/medium"
   },
   {
    "id": "sig-one-type-order-01",
    "sev": "bug/low",
    "ctx": "D36 (cr-discuss, read it): a verdict that depends on the order of PARAMETERS, positions or parts is no defect; a pick among a union's members by their POSITION in the union is one, and its fix is a refusal naming the annotation, never a search or a wait. First decide which this CR is on base-r25. If all that is left is 'one order runs, the other is refused', show the order that runs is sound (it agrees fused, --no-fusion, GRAPHIX_PAR=force and under GRAPHIX_ELAB_AUDIT=1), then delete the CR with `cr rm` in a commit citing D36 and naming the pin that holds the refusal (status DONE)."
   },
   {
    "id": "inst-settle-all-01",
    "sev": "bug/low"
   },
   {
    "id": "named-bound-arg-decides-01",
    "sev": "bug/low"
   },
   {
    "id": "written-primitive-union-binds-early-01",
    "sev": "bug/low"
   },
   {
    "id": "rec-method-union-member-01",
    "sev": "bug/low"
   },
   {
    "id": "union-read-through-bounds-01",
    "sev": "bug/low"
   },
   {
    "id": "method-covariant-union-member-01",
    "sev": "bug/low"
   },
   {
    "id": "free-cells-guarded-memo-01",
    "sev": "perf/low",
    "ctx": "A cost item: pin it by a count a test can assert or by a probe's instructions before and after (perf stat -e instructions:u), reported. A measured partial with a note is an acceptable outcome."
   },
   {
    "id": "slice-arms-composite-member-cost-01",
    "sev": "perf/low",
    "ctx": "A cost item: pin it by a count a test can assert or by a probe's instructions before and after (perf stat -e instructions:u), reported. A measured partial with a note is an acceptable outcome."
   }
  ]
 },
 {
  "lane": "25g",
  "model": "sonnet",
  "theme": "modules, dynamic loads and their tables, and what a refusal or a printed type says (types/env.rs, node/module.rs, node/mod.rs, compiler/lib.rs, typ/print.rs)",
  "items": [
   {
    "id": "dyn-module-let-shadow-01",
    "sev": "bug/medium"
   },
   {
    "id": "write-mismatch-shared-tree-01",
    "sev": "bug/medium"
   },
   {
    "id": "import-snapshot-fallthrough-01",
    "sev": "risk/medium"
   },
   {
    "id": "cross-load-dispatch-01",
    "sev": "bug/low"
   },
   {
    "id": "whitelist-sig-import-01",
    "sev": "bug/low"
   },
   {
    "id": "escaped-fn-dropped-bound-01",
    "sev": "bug/low"
   },
   {
    "id": "escaped-fn-dropped-impl-01",
    "sev": "bug/low"
   },
   {
    "id": "sig-import-fn-body-below-01",
    "sev": "bug/low"
   },
   {
    "id": "root-module-table-01",
    "sev": "bug/low"
   },
   {
    "id": "orphan-fn-late-bind-defuse-01",
    "sev": "bug/low"
   },
   {
    "id": "impl-self-sig-refusal-site-01",
    "sev": "readability/low"
   },
   {
    "id": "rigid-read-remedy-01",
    "sev": "bug/low"
   },
   {
    "id": "told-names-variable-twice-01",
    "sev": "readability/low"
   },
   {
    "id": "eta-label-hides-method-01",
    "sev": "bug/low"
   },
   {
    "id": "many-members-told-raw-01",
    "sev": "bug/low"
   },
   {
    "id": "annotation-typedef-form-01",
    "sev": "bug/low"
   },
   {
    "id": "display-open-auto-01",
    "sev": "bug/low"
   },
   {
    "id": "print-lookalike-copies-exp-01",
    "sev": "risk/low"
   },
   {
    "id": "print-parts-renamed-01",
    "sev": "risk/low"
   }
  ]
 },
 {
  "lane": "25h",
  "model": "sonnet",
  "theme": "the runtime and the shell, tests that can fail for the wrong reason, the fuzzer's oracle, cost left over from round 24, and names in messages (graphix-rt, graphix-shell, package-core testing.rs, graphix-fuzz, deep_nesting.rs, typ/tvar.rs names, contains.rs messages)",
  "items": [
   {
    "id": "settle-before-update-01",
    "sev": "risk/medium",
    "ctx": "Seen once in a full gate. Reproduce by running that one test in a loop (a few hundred runs through cx; a second lane's build is load enough, add none). If it does not reproduce, read GXRt::outstanding and the settle's answer against the test's program for a state with no task and no timer before the last update, and note what you rule out (status PARTIAL). Do not loosen the harness."
   },
   {
    "id": "piped-flood-undrained-01",
    "sev": "bug/medium"
   },
   {
    "id": "select-budget-load-01",
    "sev": "test-gap/medium",
    "ctx": "The budget is an instruction count that the box's load moved by about 1%: find what in the count depends on load (a retried or raced path) before touching the budget."
   },
   {
    "id": "callable-scope-root-01",
    "sev": "risk/low"
   },
   {
    "id": "exit-unrequested-cut-01",
    "sev": "risk/low"
   },
   {
    "id": "quiet-window-positive-waits-01",
    "sev": "risk/low"
   },
   {
    "id": "harness-wall-deadlines-gui-tui-01",
    "sev": "risk/low"
   },
   {
    "id": "throttle-window-wall-01",
    "sev": "test-gap/low"
   },
   {
    "id": "contained-image-write-unavailable-01",
    "sev": "test-gap/low",
    "ctx": "A soak finding: follow the brief's TASK rules as well (pin the minimized program in graphix-fuzz/findings/<name>-nov2026/, bless the manifests, regress clean). It may not reproduce on this box: `graphix-fuzz check` says CONTAINED here. Decide from the code which side is wrong."
   },
   {
    "id": "resolve-memo-open-refs-01",
    "sev": "risk/low"
   },
   {
    "id": "alias-retired-union-walk-01",
    "sev": "perf/low",
    "ctx": "A cost item: pin it by a count a test can assert or by a probe's instructions before and after (perf stat -e instructions:u), reported. A measured partial with a note is an acceptable outcome."
   },
   {
    "id": "chainbounds-elab-alias-01",
    "sev": "perf/low",
    "ctx": "A cost item: pin it by a count a test can assert or by a probe's instructions before and after (perf stat -e instructions:u), reported. A measured partial with a note is an acceptable outcome."
   },
   {
    "id": "call-dag-arg-walk-01",
    "sev": "perf/low",
    "ctx": "A cost item: pin it by a count a test can assert or by a probe's instructions before and after (perf stat -e instructions:u), reported. A measured partial with a note is an acceptable outcome."
   },
   {
    "id": "declared-alias-two-names-01",
    "sev": "readability/low"
   },
   {
    "id": "declared-bound-doubled-01",
    "sev": "readability/low"
   },
   {
    "id": "copy-taken-by-written-name-01",
    "sev": "bug/low"
   },
   {
    "id": "hover-held-declared-names-01",
    "sev": "readability/low"
   },
   {
    "id": "undecided-taker-open-throws-01",
    "sev": "readability/low"
   },
   {
    "id": "trait-bound-refusal-untold-01",
    "sev": "readability/low"
   },
   {
    "id": "bound-twice-result-message-01",
    "sev": "bug/low"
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
  `Read /home/eric/ptmp/cr29/briefs/common25.md first and follow it. Your role: ${role}. Your lane: ${L} (worktree /home/eric/proj/graphix-lanes/lane${L}, branch r25-${L.slice(2)}). cd there before anything else.`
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
    const before = done ? `\n\nEarlier in this lane (their commits are under yours; their reports are in ~/ptmp/cr29/r25/log.md):\n${done}` : ''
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
