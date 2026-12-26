use crate::{
    Mode, REGISTER, callable, files, mustreject,
    oracle::slow_budget,
    schedule,
    subject::{Subject, registration_image_source},
    typemorph,
    worker::{Deadline, StderrCapture, parallelism, run_child, windowed},
};
use arcstr::ArcStr;
use compact_str::CompactString;
use graphix_compiler::expr::VfsResolver;
use graphix_package_core::testing::{TestCtx, config};
use std::{collections::BTreeMap, time::Duration};
use tokio::sync::mpsc;

/// Verdict of one acceptance check (`--check` semantics: compile +
/// typecheck + analyze, never execute).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TmVerdict {
    Accept,
    Reject(String),
    /// A let-extract mutant refused that checks once the hoisted lambda's
    /// unannotated parameters carry the types its call gave them: the `let`
    /// decides them from the body alone, where the call pushed its
    /// arguments' types first. Expected, never a flip.
    AcceptTyped,
    /// The check didn't finish inside its budget: a measurement failure,
    /// never a flip ([`TmReport::hang`] is the confirmed one).
    Hung,
}

/// One subject's typemorph report: the base verdict, each probe's
/// verdict (probes run only when the base accepts), and the count of
/// candidates the printer failed to round-trip.
pub struct TmReport {
    pub base: TmVerdict,
    pub probes: Vec<Probed<TmVerdict>>,
    pub noparse: usize,
    /// Each must-reject mutant (`mustreject`) and its finding, `None`
    /// when it was refused where its rule says.
    pub rejects: Vec<Probed<Option<String>>>,
    /// The check that hung, when it hung again at the slow budget on a
    /// runtime of its own: the typechecker must stay instant.
    pub hang: Option<Probed<()>>,
}

/// One mutant of a subject and what checking it said.
#[derive(Debug)]
pub struct Probed<V> {
    pub id: String,
    pub mutant: String,
    pub verdict: V,
}

impl TmReport {
    /// The line protocol the `typemorph-one` child writes to its
    /// verdict file.
    pub fn render(&self) -> String {
        use std::fmt::Write;
        let mut s = String::new();
        match &self.base {
            TmVerdict::Accept | TmVerdict::AcceptTyped => s.push_str("BASE accept\n"),
            TmVerdict::Reject(e) => {
                let _ = writeln!(s, "BASE reject {e}");
            }
            TmVerdict::Hung => s.push_str("BASE hung\n"),
        }
        let _ = writeln!(s, "NOPARSE {}", self.noparse);
        let mut flip = |id: &str, head: &str, mutant: &str| {
            let _ = writeln!(s, "FLIP {id} {head}");
            let _ = writeln!(s, "MUTANT {}", escape_line(mutant));
        };
        for p in &self.probes {
            if let TmVerdict::Reject(e) = &p.verdict {
                flip(&p.id, e, &p.mutant);
            }
        }
        for p in &self.rejects {
            if let Some(head) = &p.verdict {
                flip(&p.id, head, &p.mutant);
            }
        }
        if let Some(p) = &self.hang {
            flip(&p.id, "HUNG: the check outlived the slow budget", &p.mutant);
        }
        for p in &self.probes {
            match p.verdict {
                TmVerdict::Accept => {
                    let _ = writeln!(s, "PROBE {} accept", p.id);
                }
                TmVerdict::AcceptTyped => {
                    let _ = writeln!(s, "PROBE {} accept-typed", p.id);
                }
                TmVerdict::Hung => {
                    let _ = writeln!(s, "PROBE {} hung", p.id);
                }
                TmVerdict::Reject(_) => (),
            }
        }
        for p in self.rejects.iter().filter(|p| p.verdict.is_none()) {
            let _ = writeln!(s, "REJECT {} ok", p.id);
        }
        s
    }

    /// The probes that, either way, came back a finding.
    pub fn flipped(&self) -> impl Iterator<Item = &str> {
        let probes =
            self.probes.iter().filter(|p| matches!(p.verdict, TmVerdict::Reject(_)));
        let rejects = self.rejects.iter().filter(|p| p.verdict.is_some());
        probes
            .map(|p| p.id.as_str())
            .chain(rejects.map(|p| p.id.as_str()))
            .chain(self.hang.iter().map(|p| p.id.as_str()))
    }
}

/// The normalized head of a rejection: the innermost cause with digit
/// runs collapsed, so positions and fresh-counter ids don't split
/// dedup buckets.
pub(crate) fn tm_error_head(e: &str) -> String {
    let line = e.lines().rev().find(|l| !l.trim().is_empty()).unwrap_or("").trim();
    let mut out = String::new();
    let mut in_digits = false;
    for c in line.chars() {
        if c.is_ascii_digit() {
            if !in_digits {
                out.push('N');
                in_digits = true;
            }
        } else {
            in_digits = false;
            out.push(c);
        }
    }
    out
}

/// Candidates per transform kind a subject's typemorph probes draw.
pub const TM_CAP: usize = 3;

/// The most checks one typemorph subject runs: its base, every
/// transform kind's probes, the typed base for a refused let-extract and
/// that probe again with its parameters typed, the typed base for the
/// must-reject families, and every family's.
pub fn tm_checks(cap: usize) -> u32 {
    let kinds = typemorph::TmKind::ALL.len() + mustreject::Family::ALL.len();
    (3 + (kinds + 1) * cap) as u32
}

/// One check of a subject's full text.
enum TmCheck {
    /// The text is not a subject.
    Unparsed(String),
    /// The check outlived its budget; the runtime is still busy with it.
    Hung,
    /// The check's answer.
    Done(anyhow::Result<graphix_compiler::rt::CheckResult>),
}

/// Check `full` on `ctx`, recording its types when `types`.
async fn tm_check(
    ctx: &TestCtx,
    full: &str,
    types: bool,
    per_check: Duration,
) -> TmCheck {
    let subj = match Subject::parse(full, "test") {
        Ok(s) => s,
        Err(e) => return TmCheck::Unparsed(e),
    };
    let resolver = VfsResolver::new(subj.table.clone());
    let text = graphix_compiler::expr::Load::Text(ArcStr::from(subj.compile_text()));
    let resolvers = vec![resolver.into()];
    let r = match types {
        true => {
            tokio::time::timeout(
                per_check,
                ctx.rt.check_with_types(text, resolvers, None),
            )
            .await
        }
        false => {
            let fut = ctx.rt.check_with_resolvers(text, resolvers, None);
            tokio::time::timeout(per_check, fut).await
        }
    };
    match r {
        Ok(r) => TmCheck::Done(r),
        Err(_) => TmCheck::Hung,
    }
}

/// Run one subject's metamorphic probes, then its must-reject probes,
/// on one warmed runtime (`GXHandle::check_with_resolvers` never
/// executes and restores the env per call; a check never fuses). Probes
/// run only when the base accepts: accept→reject is the finding. A hung
/// check leaves the runtime busy, so nothing after it is measured.
pub async fn typemorph_subject(
    code: &str,
    per_check: Duration,
    cap: usize,
) -> Result<TmReport, String> {
    let mut rt = None;
    let res = typemorph_subject_with(&mut rt, code, per_check, cap).await;
    if let Some(ctx) = rt {
        let _ = tokio::time::timeout(Duration::from_secs(5), ctx.shutdown()).await;
    }
    res
}

pub(crate) async fn typemorph_subject_with(
    rt: &mut Option<TestCtx>,
    code: &str,
    per_check: Duration,
    cap: usize,
) -> Result<TmReport, String> {
    let (sched, body) = schedule::Schedule::parse(code)?;
    let (cspec, body) = callable::CallSpec::parse(&body)?;
    let (body, files) = files::split(&body)?;
    let compose = |body_text: &str| {
        let t = sched.render(&files::render(body_text, &files));
        match &cspec {
            Some(c) => c.render(&t),
            None => t,
        }
    };
    if rt.is_none() {
        *rt = Some(tm_runtime().await?);
    }
    let ctx = rt.as_ref().unwrap();
    let accept = |c: TmCheck| match c {
        TmCheck::Unparsed(e) => TmVerdict::Reject(tm_error_head(&e)),
        TmCheck::Hung => TmVerdict::Hung,
        TmCheck::Done(Ok(_)) => TmVerdict::Accept,
        TmCheck::Done(Err(e)) => TmVerdict::Reject(tm_error_head(&format!("{e:?}"))),
    };
    let checked = tm_check(ctx, &compose(body), true, per_check).await;
    let (base, checked) = match checked {
        TmCheck::Done(Ok(c)) => (TmVerdict::Accept, Some(c)),
        other => (accept(other), None),
    };
    // Keep `checked` alive while `types` is borrowed: its arena owns the cells.
    let types = checked
        .as_ref()
        .map(|c| mustreject::TypeMap::new(&c.ide.expr_types, &c.env, "test"));
    let (probes, noparse) = typemorph::probes_with_types(body, cap, types.as_ref());
    let mut results = Vec::new();
    let mut rejects = Vec::new();
    let mut hung = match base {
        TmVerdict::Hung => Some(("base".to_string(), body.to_string())),
        _ => None,
    };
    if let (TmVerdict::Accept, Some(types)) = (&base, types.as_ref()) {
        for p in &probes {
            let mut verdict =
                accept(tm_check(ctx, &compose(&p.body), false, per_check).await);
            if verdict == TmVerdict::Hung {
                hung = Some((p.id(), p.body.clone()));
            }
            if p.kind == typemorph::TmKind::LetExtract
                && let TmVerdict::Reject(ref e) = verdict
            {
                if e.contains("is not known here")
                    || e.contains("needs its type known here")
                {
                    verdict = TmVerdict::AcceptTyped;
                } else if let Some(typed) = typemorph::extract_typed(body, p.site, |l| {
                    types.of(l).first().cloned()
                }) {
                    match tm_check(ctx, &compose(&typed), false, per_check).await {
                        TmCheck::Done(Ok(_)) => verdict = TmVerdict::AcceptTyped,
                        TmCheck::Hung => hung = Some((p.id(), typed)),
                        _ => (),
                    }
                }
            }
            results.push(Probed { id: p.id(), mutant: p.body.clone(), verdict });
            if hung.is_some() {
                break;
            }
        }
        if hung.is_none() {
            let modules: Vec<&str> =
                files.iter().filter_map(|(n, _)| n.strip_suffix(".gx")).collect();
            (rejects, hung) =
                must_reject(ctx, body, types, &modules, &compose, per_check, cap).await;
        }
    }
    if hung.is_some() {
        if let Some(old) = rt.take() {
            old.rt.abort();
            let _ = tokio::time::timeout(Duration::from_secs(5), old.shutdown()).await;
        }
    }
    let hang = match hung {
        None => None,
        Some((id, mutant)) => {
            let ctx = tm_runtime().await?;
            let full = compose(&mutant);
            let again = tm_check(&ctx, &full, false, slow_budget(per_check)).await;
            let hung = matches!(again, TmCheck::Hung);
            if hung {
                ctx.rt.abort();
            }
            let _ = tokio::time::timeout(Duration::from_secs(5), ctx.shutdown()).await;
            hung.then_some(Probed { id, mutant, verdict: () })
        }
    };
    Ok(TmReport { base, probes: results, noparse, rejects, hang })
}

/// A runtime for typemorph's checks, warmed by its registration image.
pub(crate) async fn tm_runtime() -> Result<TestCtx, String> {
    let (tx, _rx) = mpsc::channel(64);
    let sink = graphix_package_core::PrintSink::default();
    let registration = registration_image_source().await;
    TestCtx::start(
        config(tx, REGISTER, vec![], move |ctx| {
            ctx.libstate.set(sink);
        })
        .map_err(|e| format!("runtime init failed: {e:?}"))?
        .flags(Mode::Interp.flags())
        .registration(registration),
    )
    .await
    .map_err(|e| format!("runtime init failed: {e:?}"))
}

/// The must-reject half of a subject (`mustreject`): the base checked
/// again with its types, and each mutant its families build. A mutant
/// accepted is a `LEAK`; one refused away from the mutation and its rigid
/// consumer is `MISPLACED`. A mutant whose check hangs ends the families,
/// and comes back (its id and text) beside what they found before it.
async fn must_reject(
    ctx: &TestCtx,
    body: &str,
    types: &mustreject::TypeMap,
    modules: &[&str],
    compose: &impl Fn(&str) -> String,
    per_check: Duration,
    cap: usize,
) -> (Vec<Probed<Option<String>>>, Option<(String, String)>) {
    use graphix_compiler::expr::{ErrorSite, ParserContext};
    let mut out = Vec::new();
    for p in mustreject::probes(body, types, modules, cap) {
        let verdict = match tm_check(ctx, &compose(&p.body), false, per_check).await {
            TmCheck::Unparsed(_) => continue,
            TmCheck::Hung => return (out, Some((p.id(), p.body))),
            TmCheck::Done(Ok(_)) => Some(format!("LEAK: accepted at {}", p.reached)),
            TmCheck::Done(Err(e)) => {
                // an expression's, or a place alone where the refusal was
                // found with no use at hand
                let site = match e.downcast_ref::<ErrorSite>().map(|s| s.expr()) {
                    Some(x) => Some((&x.ori, x.pos)),
                    None => e.downcast_ref::<ParserContext>().map(|p| (&p.ori, p.pos)),
                };
                // a refusal found while a right site is checked is the
                // mutation's, wherever a cell it reaches places it
                let right = site.is_some_and(|(ori, pos)| {
                    mustreject::in_module(ori, "test")
                        && p.right_site(mustreject::to_body(pos))
                }) || mustreject::passed(&e, "test")
                    .into_iter()
                    .any(|pos| p.right_site(mustreject::to_body(pos)));
                let head = tm_error_head(&format!("{e:?}"));
                // triage: where the refusal was placed
                let head = match std::env::var_os("GRAPHIX_TM_SITES") {
                    None => head,
                    Some(_) => {
                        let at = e.downcast_ref::<ErrorSite>().map(|s| {
                            let x = s.expr();
                            let text: String = x.to_string().chars().take(140).collect();
                            format!("{} `{text}`", x.pos)
                        });
                        let passed: Vec<String> = mustreject::passed(&e, "test")
                            .into_iter()
                            .map(|pos| mustreject::to_body(pos).to_string())
                            .collect();
                        format!(
                            "{head} @ {} passed {passed:?} reached {}",
                            at.unwrap_or_default(),
                            p.reached
                        )
                    }
                };
                match right {
                    true if p.family.refuses_with(&head) => None,
                    true => Some(format!("WRONG REFUSAL: {head}")),
                    false => Some(format!("MISPLACED: {head}")),
                }
            }
        };
        out.push(Probed { id: p.id(), mutant: p.body, verdict });
    }
    (out, None)
}

/// Run the `typemorph-one` child on one subject: its verdict-file text,
/// and the CPU it burned.
pub async fn typemorph_child(
    prog: &str,
    per_check: Duration,
) -> (Result<String, String>, Duration) {
    // every check the subject may run, a hang's confirmation, one warmed
    // init, plus slack
    let deadline =
        per_check * tm_checks(TM_CAP) + slow_budget(per_check) + Duration::from_secs(60);
    let ms = per_check.as_millis().to_string();
    let c = run_child(
        "typemorph-one",
        &[&ms],
        &[],
        prog,
        StderrCapture::None,
        Deadline::Fixed(deadline),
    )
    .await;
    let r = match (c.status, c.verdict) {
        (None, _) => Err("child deadline".to_string()),
        (_, Some(v)) => tm_report(v),
        (Some(s), None) => Err(format!("no verdict ({s})")),
    };
    (r, c.cpu)
}

/// A `typemorph-one` verdict file: its report, or the `HARNESS` error of a
/// subject the child could not run.
pub(crate) fn tm_report(v: String) -> Result<String, String> {
    match v.strip_prefix("HARNESS ") {
        Some(e) => Err(e.trim_end().to_string()),
        None => Ok(v),
    }
}

/// A flip a verdict file reports: the probe, the normalized rejection
/// head (or `LEAK`/`MISPLACED`), and the mutant's source.
pub(crate) struct Flip {
    pub(crate) id: String,
    pub(crate) head: String,
    pub(crate) mutant: Option<String>,
}

impl Flip {
    fn harness(id: &str, head: String) -> Self {
        Flip { id: id.to_string(), head, mutant: None }
    }
}

/// `s` on one line: `\\` and `\n` escaped; `unescape_line` inverts it.
pub(crate) fn escape_line(s: &str) -> String {
    s.replace('\\', "\\\\").replace('\n', "\\n")
}

pub(crate) fn unescape_line(l: &str) -> String {
    let mut out = String::with_capacity(l.len());
    let mut chars = l.chars();
    while let Some(c) = chars.next() {
        if c != '\\' {
            out.push(c);
            continue;
        }
        match chars.next() {
            Some('n') => out.push('\n'),
            Some(c) => out.push(c),
            None => out.push('\\'),
        }
    }
    out
}

pub(crate) fn tm_flips(report: &str) -> Vec<Flip> {
    let mut out: Vec<Flip> = Vec::new();
    for l in report.lines() {
        if let Some((id, head)) = l.strip_prefix("FLIP ").and_then(|l| l.split_once(' '))
        {
            out.push(Flip { id: id.to_string(), head: head.to_string(), mutant: None });
        } else if let Some(m) = l.strip_prefix("MUTANT ")
            && let Some(f) = out.last_mut()
        {
            f.mutant = Some(unescape_line(m));
        }
    }
    out
}

/// One child per program; a subject reporting flips is confirmed by a
/// second fresh child (transforms are deterministic, so the same probe
/// id must flip again). An unconfirmed flip is reported as its own class.
pub async fn typemorph_scan(
    programs: Vec<(String, String)>,
    per_check: Duration,
) -> Vec<(String, String)> {
    let mut out = Vec::new();
    let mut noparse_total = 0usize;
    let mut per_kind: BTreeMap<CompactString, [usize; 3]> = BTreeMap::new();
    let job = |i: usize| {
        let prog = programs[i].1.clone();
        async move {
            let r = typemorph_child(&prog, per_check).await.0;
            let confirm = match &r {
                Ok(rep) if !tm_flips(rep).is_empty() => {
                    Some(typemorph_child(&prog, per_check).await.0)
                }
                _ => None,
            };
            (r, confirm)
        }
    };
    windowed(programs.len(), (parallelism() / 2).max(1), job, |i, res| {
        let name = &programs[i].0;
        let (rep, confirm) = match res {
            Err(e) => return out.push((name.clone(), format!("harness: {e}"))),
            Ok((Err(e), _)) => return out.push((name.clone(), format!("harness: {e}"))),
            Ok((Ok(rep), confirm)) => (rep, confirm),
        };
        noparse_total += rep
            .lines()
            .find_map(|l| l.strip_prefix("NOPARSE "))
            .and_then(|n| n.parse::<usize>().ok())
            .unwrap_or(0);
        for l in rep.lines() {
            let (flip, rest) = match l.split_once(' ') {
                Some(("FLIP", r)) => (true, r),
                Some(("PROBE" | "REJECT", r)) => (false, r),
                _ => continue,
            };
            let kind = rest.split(['#', ' ']).next().unwrap_or(rest);
            let n = per_kind.entry(kind.into()).or_default();
            n[0] += 1;
            n[1] += flip as usize;
            n[2] += l.ends_with(" accept-typed") as usize;
        }
        let rep2 = match confirm {
            None => return,
            Some(Err(e)) => {
                return out.push((name.clone(), format!("harness (confirm): {e}")));
            }
            Some(Ok(rep2)) => rep2,
        };
        let again: std::collections::HashSet<String> =
            tm_flips(&rep2).into_iter().map(|f| f.id).collect();
        for Flip { id, head, mutant } in tm_flips(&rep) {
            let line = if again.contains(&id) {
                let mutant = escape_line(&mutant.unwrap_or_default());
                format!("{id}: {head}\n    mutant: {mutant}")
            } else {
                format!("{id}: UNCONFIRMED (fresh-process flap)")
            };
            out.push((name.clone(), line));
        }
    })
    .await;
    if noparse_total > 0 {
        eprintln!("typemorph: {noparse_total} candidates failed print->parse round trip");
    }
    eprint!("typemorph: probes/flips per transform:");
    for (k, [n, f, typed]) in &per_kind {
        match typed {
            0 => eprint!(" {k} {n}/{f}"),
            t => eprint!(" {k} {n}/{f} ({t} accept-typed)"),
        }
    }
    eprintln!();
    out
}
/// The flips a fresh process shows that the batch child showed too, and
/// whether there are any; a flip only one of them showed is the
/// unconfirmed class.
pub(crate) fn confirmed_flips(fresh: Vec<Flip>, batch: &[String]) -> (Vec<Flip>, bool) {
    let shown = fresh.len();
    let mut kept: Vec<Flip> =
        fresh.into_iter().filter(|f| batch.contains(&f.id)).collect();
    let confirmed = !kept.is_empty();
    if kept.len() != shown || kept.len() != batch.len() {
        kept.push(Flip::harness("unconfirmed", "fresh-process flap".to_string()));
    }
    (kept, confirmed)
}
