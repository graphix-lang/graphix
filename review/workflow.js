export const meta = {
  name: 'graphix-review',
  description: 'Review of Graphix: one deep reviewer per file unit or cross-cutting dimension, each followed by a verifier that tries to refute its findings',
  phases: [
    { title: 'Review', detail: 'one deep reviewer per unit or cross-cutting dimension' },
    { title: 'Verify', detail: 'one verifier per reviewer that found something' },
  ],
}

// args is STATE/args.json, written by review/dims.py:
// {date, head, tree, state, work, repro, prev: {date, commit}, context, scope, serious, lanes, fable: [key] | null, order: [key]}
// A reviewer named in `fable` runs on Fable, the rest on Opus; with no `fable`
// every reviewer runs on the session's model. scope 'compiler' is a round over
// graphix-types and graphix-compiler; `serious` has it report serious bugs only.
// `tree` is the checkout the reviewers read; `lanes` of them run at a time. To
// finish reviewers a run lost, run again with `order` naming only those.
const S = args.state
const W = args.work
const B = W + '/bin'
const HEAD = args.head
const REPRO = args.repro
const TREE = args.tree
const LANES = args.lanes || 16
// kept outside the tree while the round runs; copied to REPRO when its CRs go in
const REPRO_ABS = S + '/repro'
const TAGS = ['bug', 'risk', 'structure', 'style', 'readability', 'perf', 'dead', 'doc-drift', 'test-gap']
const SEVS = ['critical', 'high', 'medium', 'low']
const COMPILER = args.scope === 'compiler'
const SERIOUS = args.serious
const ROUND = SERIOUS
  ? 'the final review of the Graphix compiler before its release (graphix-types and graphix-compiler: the checker, the node-walk, fusion and the JIT, the runtime, session images), for SERIOUS BUGS ONLY'
  : COMPILER
  ? 'a full code review of the Graphix compiler, days before its 1.0 release: the crates graphix-types and graphix-compiler (the parser and printer, the checker, the node-walk, fusion and the JIT, the runtime, the debugger, session images)'
  : 'a full-repository code review of Graphix'
const SCOPED = COMPILER ? `
SCOPE: only graphix-types and graphix-compiler. The stdlib, the shell, the language server, the fuzzer and the book are the way in to them, not under review: where your assignment names code outside the two crates, use it to reach the compiler. Report a defect outside them only if you meet a serious one.
The fuzzer runs daily, so an engine divergence on a shape its generator makes is unlikely to be left. What it cannot see: a bug both engines share (a wrong lowering, a wrong shared helper, a wrong rule), a type-system bug (both engines share the checker), a shape its generator does not make, and anything outside a program's trace (memory, time, the debugger, the cache). Look there.
` : ''
const PRIORITIES = SERIOUS
  ? `WHAT COUNTS, and nothing else is reported in this round: a serious correctness defect in the compiler. That is a wrong result; a crash, panic, abort or hang; memory unsafety / UB; type-checker unsoundness (the check accepts a program that then misbehaves); an ordinary valid program refused; the check and the build disagreeing; divergence between the node-walk interpreter and the JIT, between serial and parallel evaluation, between pruned and unpruned walks, between a cold run and a warm image start, or between a program run alone and one a debugger watches; memory or another resource that grows without bound under a steady workload; nondeterminism; exponential time or memory on a program someone would write; a security hole in code that handles external input. NOT reported: performance short of that, structure, style, readability, dead code, doc drift, test gaps, and any defect of medium or low severity.
Your assignment may name code outside the two compiler crates (the stdlib, the shell, the language server): use it as the way in, and report a serious defect you meet there, but do not go looking there.
This code has been through five full reviews, an outside review two days ago, and months of differential fuzzing (node-walk against JIT, cold against warm, forked against serial, pruned against unpruned). An engine divergence on a shape the fuzzer's generator makes is unlikely to be left; what the fuzzer cannot see is a bug both engines share (a wrong lowering, a wrong shared helper, a wrong rule), a type-system bug (both engines share the checker), a shape its generator does not make, and anything outside a program's trace (memory, time, the debugger, the cache). Look there. Expect few findings: a reviewer who reads everything and reports none has done the job, and a false alarm this close to release costs more than it is worth.`
  : `PRIORITIES, in order:
1. Correctness: wrong results; crashes, panics, aborts or hangs; memory unsafety / UB; type-checker unsoundness (accepts a program that then misbehaves) or incompleteness (refuses a valid one); the check and the build disagreeing; divergence between the node-walk interpreter and the JIT, between serial and parallel evaluation, between pruned and unpruned walks, or between a cold run and a warm image start; resource leaks; nondeterminism; security problems in code that handles external input.
2. Performance: needless work or allocation on hot paths (per-cycle runtime paths, the typechecker), superlinear algorithms where input size is program- or data-controlled.
3. Structure: duplicated logic (DRY), needless layers of abstraction, invalid states representable, wrong layering, functions doing too much.
4. Readability: misleading names; comments that contradict the code or narrate history (Eric's rule: a comment is allowed only for an invariant the types cannot say); dead code; confusing control flow.`
const TAGS_SEVS = SERIOUS
  ? `- Tags: bug (wrong behaviour reachable today) or risk (UB or an unsound invariant whose code trace is certain but which you could not reach from a program). No other tag in this round.
- Severity: critical (UB / memory unsafety; wrong answers or crashes on ordinary programs; unsound typing that crashes the runtime or computes with a value of the wrong type) or high (wrong answer / crash / engine divergence in a reachable less-common case; image corruption; deadlock or hang; unbounded growth; a blowup on an ordinary program). If you are unsure a defect reaches high, it does not: leave it out.`
  : `- Tags: bug (wrong behaviour reachable today), risk (latent hazard: fragile invariant, unsound API, UB not yet shown reachable), perf, structure, style (repo conventions: grouped \`use\`, anyhow, poolshark pooling, CompactString / ArcStr / LPooled string hierarchy, triomphe::Arc, parking_lot, history comments), readability, dead, doc-drift, test-gap (an important rule with no pin, or a test that cannot fail: name the code change it would miss).
- Severity: critical (UB / memory unsafety; wrong answers or crashes on ordinary programs; unsound typing that crashes the runtime), high (wrong answer / crash / engine divergence in a reachable less-common case; image corruption; deadlock or hang; a big perf cliff on ordinary programs), medium (edge-case misbehaviour, misleading diagnostics, leaks, fragile invariants likely to break), low (minor).`
const HOW_MANY = SERIOUS
  ? `- Every finding is one you would stake the release on: at most ~10, most important first, each shown by a program you ran or by a code trace you are certain of. If the code is sound, say so and return none.`
  : COMPILER
  ? `- Report critical, high and medium findings of any tag, and a low one only for wrong behaviour you observed. No style, naming or comment nits. A perf finding needs a measured cost on a program someone would write, or superlinear growth you measured; a structure or dead finding needs a specific fix that removes code and adds no layer of abstraction (prove code unreachable before calling it dead: tests not reaching it is not proof).
- Depth over breadth: at most ~12 findings, most important first. A reviewer who reads everything and reports two real defects has done better than one who reports twelve doubtful ones; if the code is sound, say so and return none.`
  : `- Every structure/readability/perf finding needs a specific, actionable fix that adds no layer of abstraction.
- Depth over breadth: at most ~20 findings, most important first. No trivia, no rustfmt-level nits, nothing a compiler warning already says. If the code is healthy, say so and return few findings — do not pad.`

const FINDINGS = {
  type: 'object',
  properties: {
    summary: { type: 'string', description: '2-6 sentences: what this code does and your overall assessment of its health (for a re-run dimension: the per-file tally; for a design reviewer: the design assessment its assignment asks for)' },
    findings: {
      type: 'array',
      items: {
        type: 'object',
        properties: {
          title: { type: 'string', description: 'one line, <= 90 chars' },
          tag: { type: 'string', enum: TAGS },
          severity: { type: 'string', enum: SEVS },
          evidence: { type: 'string', enum: ['ran', 'read'], description: 'ran: you executed a program/test and observed the defect; read: established by reading the code only' },
          description: { type: 'string', description: 'precise statement of the defect, citing the code (file:line is fine here)' },
          failure_scenario: { type: 'string', description: 'concrete input/program/state -> wrong outcome (bug/risk); for others, the concrete cost' },
          suggested_fix: { type: 'string' },
          probe: { type: 'string', description: 'the command you ran and what it printed (abridged), or "not run"' },
          repro_path: { type: 'string', description: `repo-relative path of the saved repro under ${REPRO}/, or empty` },
          cr_file: { type: 'string', description: 'repo-relative file the CR goes in' },
          cr_line: { type: 'integer', description: '1-based line at HEAD the CR annotates; it is inserted above this line' },
          cr_anchor: { type: 'string', description: 'exact text of that line, trimmed' },
          cr_text: { type: 'string', description: 'the CR body, without the "// CR claude for <who>: [tag/sev]" prefix and without a trailing id' },
          addressee: { type: 'string', enum: ['eric', 'claude'] },
        },
        required: ['title', 'tag', 'severity', 'evidence', 'description', 'failure_scenario', 'suggested_fix', 'probe', 'repro_path', 'cr_file', 'cr_line', 'cr_anchor', 'cr_text', 'addressee'],
      },
    },
  },
  required: ['summary', 'findings'],
}

const PRE = (key) => `You are one reviewer in ${ROUND}, commissioned by its author Eric. The tree under review is ${TREE}, a checkout of commit ${HEAD}: read, grep and run git there, never in /home/eric/proj/graphix, where other people are working. CLAUDE.md (already in your context) holds the project's main rules and the intended language semantics in brief; the design docs in design/ (index: design/README.md) hold every rule as built. Read the docs of what you review, and treat both as the spec.

CONTEXT: ${args.context} Review the code as it stands; a fix that looks narrow (one site of a rule that applies at several, a symptom treated instead of the root cause) is worth a finding.

Another agent will try to refute each of your findings, and what survives goes into the code as CRs as you wrote it. So be accurate. Confirm by running wherever you can, and drop a suspicion you could not substantiate rather than report it at low confidence. Precision matters more than count.

${PRIORITIES}
${SCOPED}
GROUND RULES
- You are READ-ONLY with respect to the repository, except that you may create repro files under ${REPRO_ABS}/. Never commit, never run an \`hx cr\` command that writes, never run cargo fmt. Scratch files go under ${W}/work/${key}/ (create it).
- Prebuilt DEBUG binaries at HEAD (debug assertions and overflow checks on, opt-level s):
  * ${B}/graphix — \`timeout -s KILL 30 ${B}/graphix --no-cache prog.gx\` runs a program and prints the value of its last expression each time it updates. It never exits on its own: let the timeout kill it (exit 137), or end the program with a gated exit, e.g. \`sys::exit(sys::time::after_idle(duration:100.ms, 0))\` as a statement before the final expression. \`--check\` parses + typechecks only (the check alone); \`--expand\` builds too and prints every seq's lowered machine. \`--no-fusion\` runs the node-walk only. \`${B}/graphix fmt --stdout f.gx\` formats. \`${B}/graphix lsp\` is the language server on stdio. Without --no-cache a session image is written/read under $XDG_CACHE_HOME/graphix/ — point XDG_CACHE_HOME into your scratch dir whenever you run without --no-cache.
  * ${B}/graphix-fuzz — \`timeout -s KILL 180 ${B}/graphix-fuzz check prog.gx\` runs a program under the node-walk vs the JIT, each with no cache vs cold image vs warm image, forked-parallel vs serial and pruned vs unpruned, and the check against the build, and prints AGREE, or DIVERGENCE (exit 1) with both outcomes. A program for the fuzzer must NOT call sys::exit (the fuzzer ends the run itself; with sys::exit, timers, random values or the wall clock it prints EXCLUDED: nothing was compared, so the probe proves nothing). \`graphix-fuzz run prog.gx\` prints every mode's outcome plus fusion stats — use it to confirm an expression actually FUSED (top-level code or code with effects does not fuse; a JIT probe that never fuses proves nothing). Only check, run, minimize and typemorph <file> are available.
  * Env knobs (design/debugging.md lists all): GRAPHIX_PAR=off|auto|force, GRAPHIX_PAR_AUDIT=1, GRAPHIX_PRUNE=off|on|audit, GRAPHIX_ELAB_AUDIT=1, GRAPHIX_FUSE_SERIAL=1, GRAPHIX_TASK_AUDIT=1, GRAPHIX_DUMP_CLIF=1, GRAPHIX_DBG_BIND=1, GRAPHIX_PROFILE=1.
- Before reading or writing ANY Graphix code (.gx/.gxi, or Graphix inside Rust test strings), Read /home/eric/.claude/skills/graphix-lang/SKILL.md, and the topic file beside it that its table names for what you are writing — Graphix is not in your training data.
- git: ALWAYS pass --no-ext-diff to git diff / git show / git log -p (the configured external diff tool dies mid-diff).
- ../netidx (sibling checkout) holds graphix-package-netidx-admin, an external consumer of these crates: grep it too before calling anything dead or unused.
- Open CRs already in the tree are listed in ${S}/open_crs.txt (\`hx cr show <id>\` prints one). Do not re-report what an open CR already says; a new aspect of it may be a finding that cites its id. Eric's rulings on questions of language and design are in /home/eric/ptmp/cr-discuss.md under "Ruled" (long: grep it): search it before you report a rule itself as wrong, and never report a ruled behaviour as a bug.
- GUI: never open a window on the desktop: run GUI programs only as \`env -u WAYLAND_DISPLAY -u DISPLAY ...\` or check them with --check. Package manager: reproduce only in a throwaway copy under your scratch dir, never against ~/.config or the repo's own manifests. Network: localhost only.
- RESOURCES (an earlier review exhausted this machine's memory and the session was killed; follow these strictly): the two binaries are memory-capped wrappers (6 GB / 10 GB per run, no swap, all probes share a 40 GB pool). A run killed by the cap prints "[probe] OOM-KILLED: ..." and exits 251 — runaway memory, NOT a hang (a timeout kill is a silent 137). A REASONABLE program hitting the cap is itself a finding — record it, don't retry it bigger. Run any other program you write (python drivers, etc.) under \`timeout -s KILL N\` too. Never leave processes running after your command returns: no nohup, no trailing &, no setsid/disown, no run_in_background loops. Every probe runs under \`timeout -s KILL N\` with N <= 180. At most 2 probe processes at a time: no \`xargs -P\`, no parallel fuzz loops; a self-written fuzz/mutation loop runs at most ~150 iterations. No perf. Generated inputs under ~50 MB. About ${LANES} review agents share this machine: timings are noisy, so re-run a slow or timed-out probe alone before calling it a hang.
- Cargo: avoid it — the build directory is shared by many agents. Only when NO program/CLI path can reach a defect may you write a temporary integration test (in the owning crate's tests/ dir, named review_<key_with_underscores>_<n>.rs) and run exactly \`cd ${TREE} && CARGO_TARGET_DIR=${W}/target flock ${W}/cargo.lock timeout -s KILL 2400 cargo test -p <crate> --test <that name> -- --nocapture\` (builds serialize on a lock: expect waits). Afterwards MOVE that file to ${REPRO_ABS}/ if it demonstrates a defect, else delete it — never leave it under tests/. Never run any other cargo command.
- Comments and docs in this tree go stale fast; trust the code. Where code and CLAUDE.md or a design doc disagree, that is a finding — say which side you believe is wrong. CLAUDE.md drift: put cr_file "CLAUDE.md" with the line; it goes in the summary doc, not a CR.

WHAT TO REPORT
${TAGS_SEVS}
- A bug needs evidence "ran" wherever a program can reach the code: save the smallest program that shows it as ${REPRO_ABS}/${key}-<short-slug>.gx (or .sh / .py / .rs) with a header comment giving the title, the exact command, the expected and the observed output, and put that path in repro_path. A bug you could not trigger is a risk unless the code trace is certain. Agreement between engines on a WRONG answer is still a bug: decide the intended value from CLAUDE.md first. Before reporting that the check wrongly refuses or accepts a program, make sure the program is what you think it is: --check the smallest variant that differs only in the point at issue.
${HOW_MANY}

THE CR (each finding becomes one comment in the code, inserted verbatim)
- cr_line is the line the comment annotates (the CR is inserted ABOVE it, at that line's indentation); cr_anchor is that line's exact trimmed text. It must be code, never inside a string literal (for a Graphix fixture inside a Rust string, annotate the Rust line that opens the fixture) and never inside a multi-line comment or doc block (annotate the item below it). In .gx/.gxi files it must start an expression, a select arm, an impl/trait method, a struct-literal field or an interface item. In .md files it becomes an HTML comment above the line (never inside a code fence: annotate the line that opens the fence).
- cr_text: plain words: what is wrong, what it causes, what would fix it, and the evidence: "probe: ${REPRO}/<file>" when you ran it, or "Found by reading; not run." when you did not. Cite other code by symbol (never by line number: CR text is frozen). No history, no hedging filler. Usually 2-6 sentences.
- addressee: "eric" when it needs Eric's decision (a language or semantics rule, a design trade-off, a security or platform policy); "claude" for a bug with a clear fix, a doc fix, a test gap, a refactor or a local optimization.

Your key is "${key}". Your specific assignment is in ${S}/prompts/${key}.md — Read it first, then do the work.`

const VERDICTS = {
  type: 'object',
  properties: {
    verdicts: {
      type: 'array',
      items: {
        type: 'object',
        properties: {
          n: { type: 'integer', description: 'the finding\'s number, from 1' },
          verdict: { type: 'string', enum: ['confirmed', 'refuted', 'unproven'], description: 'confirmed: you saw it happen, or traced it with certainty where no program can reach it; refuted: it does not happen, or what happens is intended; unproven: neither' },
          severity: { type: 'string', enum: SEVS, description: 'your own judgment, whatever the reviewer said' },
          reason: { type: 'string', description: 'what you ran and saw, or the trace; for a refutation, the rule or ruling that makes it intended' },
          cr_text: { type: 'string', description: 'the CR body corrected where the reviewer\'s is wrong or unclear, else empty' },
        },
        required: ['n', 'verdict', 'severity', 'reason', 'cr_text'],
      },
    },
  },
  required: ['verdicts'],
}

const VERIFY = (key, findings) => `${PRE(key).split('\n\nWHAT TO REPORT\n')[0]}

YOU ARE NOT THE REVIEWER: the ground rules above are yours too, but your job is to check the report of reviewer "${key}", given below. Try to REFUTE each finding. Do not take the reviewer's word for anything: run its repro yourself and read the output, read the code it cites, and look for the reason it is wrong:
- the program is not what the reviewer thinks it is (check the smallest variant that differs only in the point at issue), or the wrong value is in fact the intended one by CLAUDE.md, a design doc or a ruling in /home/eric/ptmp/cr-discuss.md;
- the state it needs cannot arise (a caller rules it out, a type does);
- for perf: the cost is not there when you measure it again, or only on a program nobody would write (that is low);
- for dead: something does reach it (another crate, ../netidx, a feature, another platform);
- for structure: the fix does not remove code, or adds a layer;
- the suggested fix would break a rule the reviewer did not mention: then keep the finding and correct the CR's text.
Judge severity yourself, by this scale:
${TAGS_SEVS}
Do not look for new findings. Put your scratch files in ${W}/work/verify-${key}/. One verdict for every finding, by its number.

THE FINDINGS
${findings.map((f, i) => `### ${i + 1}. ${f.title}\n${JSON.stringify({ ...f, title: undefined }, null, 1)}`).join('\n\n')}`

const FABLE = new Set(args.fable || [])
const queue = args.order.slice()
log(`${queue.length} reviewers in ${LANES} lanes`)

const lane = async () => {
  const out = []
  let lost = 0
  while (queue.length && lost < 3) {
    const key = queue.shift()
    const model = args.fable ? (FABLE.has(key) ? 'fable' : 'opus') : 'session'
    const opts = args.fable ? { model } : {}
    const ask = (prompt, o) => agent(prompt, { ...opts, ...o }).catch(() => null)
    const r = await ask(PRE(key), { label: key, phase: 'Review', schema: FINDINGS })
    lost = r ? 0 : lost + 1
    const v = r && r.findings.length
      ? await ask(VERIFY(key, r.findings), { label: `verify:${key}`, phase: 'Verify', schema: VERDICTS })
      : null
    const count = (x) => (v ? v.verdicts.filter((d) => d.verdict === x).length : 0)
    out.push({ key, model, missing: !r, n: r ? r.findings.length : 0, unverified: !!(r && r.findings.length && !v),
      confirmed: count('confirmed'), refuted: count('refuted'), unproven: count('unproven') })
  }
  return out
}
const results = (await parallel(Array.from({ length: LANES }, () => lane))).filter(Boolean).flat()
const sum = (k) => results.reduce((a, r) => a + r[k], 0)
return {
  reviewed: results.filter((r) => !r.missing).length,
  missing: results.filter((r) => r.missing).map((r) => r.key).concat(queue),
  unverified: results.filter((r) => r.unverified).map((r) => r.key),
  findings: sum('n'), confirmed: sum('confirmed'), refuted: sum('refuted'), unproven: sum('unproven'),
}
