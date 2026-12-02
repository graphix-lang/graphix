//! Build every example program under `book/src/examples` and every
//! bench program against the full shell environment, as `graphix
//! --expand` does: checked, elaborated and fused, never run. And
//! check every ```graphix fence and REPL type readout written inline in the book.

use anyhow::{Context, Result, anyhow};
use compact_str::{CompactString, format_compact};
use futures::{StreamExt, stream};
use graphix_compiler::rt::GXRt;
use graphix_compiler::{
    CFlag, ExecState, Node, Saved, Scope, compile_stmt,
    expr::{Expr, Load, Origin, parser},
    shown_type,
};
use graphix_package::register_packages;
use graphix_package_core::testing::renumbered;
use graphix_shell::{CacheMode, Mode, ShellBuilder};
use poolshark::local::LPooled;
use std::{
    collections::HashSet,
    fs,
    path::{Path, PathBuf},
};

/// Every `.gx` file under `dir`, recursively, EXCEPT files that are a
/// `mod <stem>;` submodule of a sibling — those only compile as part
/// of their parent (e.g. the gui examples' shared `icon.gx`).
fn example_files(dir: &Path) -> Result<Vec<PathBuf>> {
    let mut dirs = vec![dir.to_path_buf()];
    let mut files = vec![];
    while let Some(d) = dirs.pop() {
        let mut submodules: HashSet<String> = HashSet::new();
        let mut here = vec![];
        for e in fs::read_dir(&d).with_context(|| d.display().to_string())? {
            let p = e?.path();
            if p.is_dir() {
                dirs.push(p);
            } else if p.extension().is_some_and(|x| x == "gx") {
                for line in fs::read_to_string(&p)?.lines() {
                    if let Some(m) = line.trim().strip_prefix("mod ")
                        && let Some(name) = m.strip_suffix(';')
                    {
                        submodules.insert(name.trim().to_string());
                    }
                }
                here.push(p);
            }
        }
        files.extend(here.into_iter().filter(|p| {
            p.file_stem().and_then(|s| s.to_str()).is_none_or(|s| !submodules.contains(s))
        }));
    }
    files.sort();
    Ok(files)
}

#[tokio::test(flavor = "multi_thread")]
async fn examples_compile() -> Result<()> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let mut files = example_files(&root.join("book/src/examples"))?;
    assert!(files.len() >= 100, "examples dir looks wrong: only {} files", files.len());
    files.extend(example_files(&root.join("bench"))?);
    let failures: Vec<String> = stream::iter(files)
        .map(|f| async move {
            let r = ShellBuilder::default()
                .cache(CacheMode::Off)
                // CR claude for claude: [test-gap/medium] The examples build without
                // CFlag::WarningsAreErrors, so a warning the check prints still passes
                // the gate. Example: input_vim with its Insert write made constant
                // (`mode <- `Insert`, the trap the input page names) prints "constants
                // in an arm do not fire", and the build returns Ok. All 129 book
                // examples and 43 bench programs check clean under -W error today.
                // Adding CFlag::WarningsAreErrors here costs nothing, and every warning
                // the check knows (a constant arm write, a catch that never reads its
                // binder, `until` without `live`) then fails the gate for the
                // documentation corpus. probe:
                // design/review-2026-11-16/repro/examples-tui-warning-passes-gate.sh
                // (examples-tui-02)
                .enable_flags(CFlag::ExpandSeq.into())
                .mode(Mode::Check(Load::File(f.clone())))
                .build()
                .expect("building shell")
                .check()
                .await;
            r.err().map(|e| format!("{}: {e:#}", f.display()))
        })
        .buffer_unordered(8)
        .filter_map(|r| async move { r })
        .collect()
        .await;
    assert!(
        failures.is_empty(),
        "{} example(s) failed to compile:\n{}",
        failures.len(),
        failures.join("\n")
    );
    Ok(())
}

/// A ```graphix fence of a book page: its info string after `graphix`,
/// its body, where it starts, and, for a `refused` fence followed by a
/// transcript of the refusal, the transcript's last line.
struct Fence {
    page: PathBuf,
    at: String,
    line: usize,
    tag: String,
    body: String,
    shown: Option<String>,
}

/// The fence a page is inside.
enum Open {
    Graphix(Fence),
    Other(String),
}

/// A transcript's error message: its last line without the cause's
/// number, if it shows an error.
fn shown_error(transcript: &str) -> Option<String> {
    if !transcript.contains("Error:") {
        return None;
    }
    let last = transcript.lines().rev().find(|l| !l.trim().is_empty())?.trim();
    let msg = last.split_once(": ").filter(|(n, _)| n.parse::<u32>().is_ok());
    Some(msg.map_or(last, |(_, m)| m).to_string())
}

/// The ```graphix fences a page holds, in order, each with the error
/// transcript written after it, if any.
fn page_fences(page: &Path, text: &str, fences: &mut Vec<Fence>) {
    let mut open: Option<Open> = None;
    let mut refused: Option<usize> = None;
    for (n, line) in text.lines().enumerate() {
        // an opening fence's info string holds no backtick (CommonMark):
        // "```x```" is inline code
        let fence = line.starts_with("```")
            && (open.is_some() || !line.trim_start_matches('`').contains('`'));
        match (&mut open, fence) {
            (None, false) => (),
            (None, true) => {
                open = Some(match line.strip_prefix("```graphix") {
                    Some(tag) => Open::Graphix(Fence {
                        page: page.to_path_buf(),
                        at: format!("{}:{}", page.display(), n + 1),
                        line: n + 1,
                        tag: tag.trim().to_string(),
                        body: String::new(),
                        shown: None,
                    }),
                    // CR claude for claude: [test-gap/low] A fence opened with a bare
                    // ``` is `Open::Other` and is never checked, though some hold
                    // programs. book/src/udt/polymorphic.md has three (its FoodKind,
                    // Point3 and refused Point3 examples) and udt/variants.md has one.
                    // They have drifted. The page shows `{x: 1, y: 1, z: 3.14}` where
                    // the program prints `{x: 1.0, y: 1.0, z: 3.14}`. It shows
                    // `Point3<'a: [Int, Real]> does not contain {x: string, ..}` where
                    // the check says `Point3<'a: unbound within Number> does not
                    // contain { x: string, .. }`. Tag them: `graphix`,
                    // `graphix,refused` with its transcript, or `graphix,ignore`. Then
                    // have `page_fences` require an info string on every opening fence
                    // (`text` for output and transcripts), so the next untagged program
                    // is reported. probe:
                    // design/review-2026-11-16/repro/tests-shell-compiler-b-untagged-fences.sh
                    // (tests-shell-compiler-b-03)
                    None => Open::Other(String::new()),
                })
            }
            (Some(_), true) => match open.take() {
                Some(Open::Graphix(f)) => {
                    refused = matches!(Claim::of(&f.tag), Claim::Refused)
                        .then_some(fences.len());
                    fences.push(f)
                }
                Some(Open::Other(body)) => {
                    if let Some(i) = refused.take() {
                        fences[i].shown = shown_error(&body)
                    }
                }
                None => (),
            },
            (Some(Open::Graphix(Fence { body, .. }) | Open::Other(body)), false) => {
                body.push_str(line);
                body.push('\n')
            }
        }
    }
}

fn book_fences(dir: &Path, fences: &mut Vec<Fence>) -> Result<()> {
    for e in fs::read_dir(dir).with_context(|| dir.display().to_string())? {
        let p = e?.path();
        if p.is_dir() {
            book_fences(&p, fences)?;
        } else if p.extension().is_some_and(|x| x == "md") {
            let text = fs::read_to_string(&p)?;
            page_fences(&p, &text, fences);
        }
    }
    Ok(())
}

/// The check's verdict on `text` as a script, or the reason it does not
/// parse as one.
async fn check(text: &str) -> Result<Result<()>> {
    parser::parse(Origin::unspecified(text))?;
    Ok(ShellBuilder::default()
        .cache(CacheMode::Off)
        .mode(Mode::Check(Load::Text(text.into())))
        .build()
        .expect("building shell")
        .check()
        .await)
}

/// What the book claims of a ```graphix fence, by its info string.
enum Claim {
    /// `ignore`: a schematic fragment, nothing.
    Nothing,
    ReplSetup,
    /// `sig`: an interface, which parses.
    Sig,
    /// `fragment`: a program that parses, written against names a page
    /// assumes.
    Fragment,
    /// `refused`: a program the check refuses.
    Refused,
    /// `cases`: one program a line, each `ok <program>`, which the check
    /// accepts, or `no "<text>" <program>`, which it refuses with `text` in
    /// its message ([`Case`]).
    Cases,
    /// untagged: a program the check accepts, or a REPL transcript whose
    /// inputs are checked in their page's REPL session.
    Accepted,
}

impl Claim {
    fn of(tag: &str) -> Self {
        let has = |t| tag.split(',').any(|x| x.trim() == t);
        match () {
            () if has("ignore") => Self::Nothing,
            () if has("repl") => Self::ReplSetup,
            () if has("sig") => Self::Sig,
            () if has("fragment") => Self::Fragment,
            () if has("refused") => Self::Refused,
            () if has("cases") => Self::Cases,
            () => Self::Accepted,
        }
    }
}

struct Repl {
    ctx: ExecState,
    scope: Scope,
    nodes: LPooled<Vec<Node>>,
}

impl Repl {
    async fn new() -> Result<Self> {
        let mut ctx = GXRt::new_state()?;
        let packages = graphix_shell::stdlib_packages();
        let (resolver, root) =
            register_packages(&mut ctx, packages.iter().map(|p| &**p))?;
        let resolvers = std::sync::Arc::from([resolver]);
        let mut repl = Self { ctx, scope: Scope::root(), nodes: LPooled::take() };
        for e in parser::parse(Origin::unspecified(&root))?.iter() {
            let e = e.resolve_modules(&resolvers, None).await?;
            repl.statement(e)?;
        }
        Ok(repl)
    }

    fn statement(&mut self, e: Expr) -> Result<CompactString> {
        // CR claude for claude: [structure/low] `Repl` re-implements the shell's REPL
        // and drifts from it. `GX::compile` compiles each line under the session's
        // flags, which in `Mode::Repl` hold `CFlag::ReplaceImports`. It also resolves
        // the line's modules, prunes the last batch's `<-` targets from static
        // resolution and opens a block-type load. The shell prints `-:` through
        // formatting this file copies. Here each input compiles under `CheckOnly |
        // FusionDisabled` alone. So `〉use array::len`, `〉use str::len`, `〉len("abc")`,
        // which the REPL answers `-: i64`, is refused here as "`len` is already
        // imported". A transcript that depends on the other steps is judged by rules
        // the REPL does not apply. Compile with the REPL's flags, and move
        // `GX::compile`'s per-line loop and the shell's readout into functions both
        // call. probe:
        // design/review-2026-11-16/repro/tests-shell-compiler-b-gate-repl-flags.sh
        // (tests-shell-compiler-b-04)
        let (n, scope) = compile_stmt(
            &mut self.ctx.view(),
            CFlag::CheckOnly | CFlag::FusionDisabled,
            &self.scope,
            e,
        )?;
        let shown =
            graphix_lsp::display_type(&shown_type(&self.ctx.env, &self.scope, &n));
        self.scope = scope;
        self.nodes.push(n);
        Ok(shown)
    }

    fn input(&mut self, text: &str) -> Result<CompactString> {
        let exprs = parser::parse(Origin::unspecified(text))?;
        let saved = Saved::take(&mut self.ctx);
        let scope = self.scope.clone();
        let before = self.nodes.len();
        let mut shown = CompactString::default();
        for e in exprs.iter() {
            match self.statement(e.clone()) {
                Ok(t) => shown = t,
                Err(e) => {
                    for mut node in self.nodes.drain(before..).rev() {
                        node.delete(&mut self.ctx.view());
                    }
                    self.scope = scope;
                    saved.restore(&mut self.ctx);
                    return Err(e);
                }
            }
        }
        Ok(shown)
    }

    fn transcript(&mut self, text: &str) -> Result<()> {
        let mut lines = text.lines().peekable();
        while let Some(line) = lines.next() {
            let Some(input) = line.strip_prefix('〉') else { continue };
            let mut shown = None;
            // CR claude for claude: [test-gap/medium] A transcript's refusal is checked
            // only for refusing. The message on the page's `error:` line is dropped,
            // whereas a `refused` fence's transcript must match (`shown_error`).
            // book/src/functions/polymorphism.md's `eq(v, v)` shows "'a must be
            // Discernible, but [..] holds ..". The check now says "[..] must be
            // Discernible here, but it holds ..", and the gate is green. An input
            // refused for a reason other than the one the page shows passes too. Keep
            // the shown message (the text after `error: ... ` with its wrapped lines
            // joined, or the last `N: ` line) and require the refusal's `{e:#}` to
            // contain it, then update the page. probe:
            // design/review-2026-11-16/repro/tests-shell-compiler-b-repl-refusal-text.sh
            // (tests-shell-compiler-b-01)
            let mut refused = false;
            while let Some(line) = lines.next_if(|l| !l.starts_with('〉')) {
                if let Some(typ) = line.strip_prefix("-:") {
                    shown = Some(typ.trim());
                }
                // a refusal's message, never a value that is an error
                refused |= line.starts_with("Error: ") || line.starts_with("error: ");
            }
            let result = self.input(input);
            if let Some(shown) = shown {
                let actual = result.with_context(|| format_compact!("input {input}"))?;
                anyhow::ensure!(
                    renumbered(&actual) == renumbered(shown),
                    "input {input}: the page shows -: {shown}, the check says -: {actual}"
                );
            // CR claude for claude: [test-gap/low] When a transcript shows a refused
            // input, this checks only that the input is refused, never the message. A
            // `refused` fence's message is compared through `shown_error`. Two book
            // transcripts have drifted unnoticed: fundamental_types.md shows `in:
            // i64:1` for `!1` (the printer now writes `1`), and polymorphism.md shows
            // `'a must be Discernible, but ...` for `eq(v, v)` (now `[..] must be
            // Discernible here, but it holds ...`). Compare the transcript's last line,
            // after its `N: ` or `error: ... ` prefix, with the error chain as
            // `fence_failure` does for a refused fence, and fix the two pages. probe:
            // design/review-2026-11-16/repro/book-core-transcript-messages.sh
            // (book-core-05)
            } else if refused {
                anyhow::ensure!(
                    result.is_err(),
                    "input {input}: the page shows a refusal, but the check accepts it"
                );
            } else {
                result.with_context(|| format_compact!("input {input}"))?;
            }
        }
        Ok(())
    }
}

impl Drop for Repl {
    fn drop(&mut self) {
        for mut node in self.nodes.drain(..).rev() {
            node.delete(&mut self.ctx.view());
        }
    }
}

#[tokio::test]
async fn transcript_type_readouts_are_checked() -> Result<()> {
    let mut repl = Repl::new().await?;
    repl.transcript("〉let x = 1\n〉x\n-: i64\n1\n")?;
    let error = repl.transcript("〉x\n-: string\n1\n").unwrap_err();
    assert!(error.to_string().contains("the page shows -: string"));
    assert_eq!(renumbered("('_123, '_123, '_456)"), "('_0, '_0, '_1)");
    assert_ne!(renumbered("('_123, '_123)"), renumbered("('_1, '_2)"));
    Ok(())
}

/// A `refused` fence says nothing the gate can check unless the page
/// shows the refusal it means, so one with no error transcript is a
/// failure and one with a transcript must refuse with that message.
#[tokio::test(flavor = "multi_thread")]
async fn refused_fences_need_a_transcript() -> Result<()> {
    let body = "let x: i64 = \"a\";\nx\n";
    let fence = "```graphix,refused\nlet x: i64 = \"a\";\nx\n```\n";
    let mut fences = vec![];
    page_fences(Path::new("page.md"), fence, &mut fences);
    assert_eq!(fences.len(), 1);
    let missing = fence_failure(&fences[0])
        .await
        .expect("a refused fence with no error transcript is reported");
    assert!(missing.contains("no error transcript"), "{missing}");

    let msg = check(body).await?.unwrap_err().root_cause().to_string();
    let page = format!(
        "{fence}\n```\n$ graphix test.gx\nError: in file test.gx\n\nCaused by:\n    0: {msg}\n```\n"
    );
    let mut fences = vec![];
    page_fences(Path::new("page.md"), &page, &mut fences);
    assert_eq!(fences.len(), 1);
    assert_eq!(fences[0].shown.as_deref(), Some(msg.as_str()));
    assert_eq!(fence_failure(&fences[0]).await, None);

    let page = page.replace(msg.as_str(), "string does not contain i64");
    let mut fences = vec![];
    page_fences(Path::new("page.md"), &page, &mut fences);
    let stale = fence_failure(&fences[0]).await.expect("a stale transcript is reported");
    assert!(stale.contains("the page shows"), "{stale}");
    Ok(())
}

/// A line of inline code between triple backticks opens no fence, so the
/// fences after it pair as written.
#[test]
fn inline_code_opens_no_fence() {
    let page = "```(1, w, _)```\n\n```graphix,refused\nlet x: i64 = \"a\";\nx\n```\n\n\
                ```\nError: in file test.gx\n    0: no\n```\n";
    let mut fences = vec![];
    page_fences(Path::new("page.md"), page, &mut fences);
    assert_eq!(fences.len(), 1);
    assert_eq!(fences[0].tag, ",refused");
    assert_eq!(fences[0].body, "let x: i64 = \"a\";\nx\n");
    assert_eq!(fences[0].shown.as_deref(), Some("no"));
}

/// One line of a `cases` fence.
enum Case<'a> {
    Accepted(&'a str),
    Refused { text: &'a str, program: &'a str },
}

impl<'a> Case<'a> {
    fn parse(line: &'a str) -> Result<Self> {
        if let Some(program) = line.strip_prefix("ok ") {
            return Ok(Case::Accepted(program.trim()));
        }
        let (text, program) =
            line.strip_prefix("no \"").and_then(|rest| rest.split_once('"')).ok_or_else(
                || anyhow!("a case is `ok <program>` or `no \"<text>\" <program>`"),
            )?;
        Ok(Case::Refused { text, program: program.trim() })
    }

    /// Why the line's claim is false, if it is false.
    async fn failure(&self) -> Option<anyhow::Error> {
        // a parse error is a refusal too, of a program written wrong on purpose
        let verdict = |r: Result<Result<()>>| r.and_then(|r| r).err();
        match self {
            // CR claude for claude: [test-gap/low] An `ok` case is judged by the check
            // alone: `check` runs Mode::Check without CFlag::ExpandSeq, which adds
            // CheckOnly, so the program is never elaborated or fused. An `ok` line the
            // build refuses (elaboration refusing what the check accepted, a
            // type-system bug by CLAUDE.md) or fusion panics on would pass the gate,
            // while the book's example files are built with ExpandSeq. Judge an
            // accepted case with the same ExpandSeq build examples_compile uses. All
            // 351 ok lines build and agree under graphix-fuzz check today, so this is a
            // gap, not a live failure. Found by running every ok line through `graphix
            // --expand`; not run as a test. (lang-skill-06)
            Case::Accepted(program) => verdict(check(program).await),
            Case::Refused { text, program } => match verdict(check(program).await) {
                None => Some(anyhow!("the case says refused, but the check accepts it")),
                Some(e) if !format!("{e:#}").contains(text) => {
                    Some(anyhow!("the case says `{text}`, the check says {e:#}"))
                }
                Some(_) => None,
            },
        }
    }
}

/// Every false line of a `cases` fence, each at its own line.
async fn case_failures(f: &Fence) -> Option<String> {
    let mut failed = vec![];
    for (i, line) in f.body.lines().enumerate().filter(|(_, l)| !l.trim().is_empty()) {
        let failure = match Case::parse(line) {
            Ok(case) => case.failure().await,
            Err(e) => Some(e),
        };
        if let Some(e) = failure {
            failed.push(format!(
                "{}:{}: {line}\n    {e:#}",
                f.page.display(),
                f.line + 1 + i
            ));
        }
    }
    (!failed.is_empty()).then(|| failed.join("\n"))
}

/// Why the page's claim about `f` is false, if it is false: the fence
/// must hold what its tag says, and a `refused` fence must show which
/// refusal.
async fn fence_failure(f: &Fence) -> Option<String> {
    let failed = match Claim::of(&f.tag) {
        Claim::Nothing => return None,
        Claim::Cases => return case_failures(f).await,
        Claim::Sig => parser::parse_sig(Origin::unspecified(&f.body)).err(),
        Claim::Fragment => parser::parse(Origin::unspecified(&f.body)).err(),
        Claim::ReplSetup => return None,
        Claim::Accepted if f.body.contains('〉') => return None,
        // CR claude for claude: [test-gap/low] An accepted fence is only checked, never
        // run. So the outputs the book prints after one (the `$ graphix test.gx`
        // blocks: connect.md's 0..10, select.md's 42/15/7 and its slice, struct,
        // variant and or-pattern outputs, semantics.md's `4` and `5 3 2`, labeled.md's
        // 84, use.md's map output) and every transcript's value lines are pinned by
        // nothing. No other test pins them either. A change to connect queuing, select
        // firing or printing would leave them wrong with this gate green. For an
        // untagged fence whose next plain fence starts with `$ graphix` and shows no
        // `Error:`, run the program through the shell (as `common::graphix` does in the
        // shell tests) and compare its printed lines. Skip fences that subscribe to
        // netidx. Found by reading; not run. (book-core-06)
        Claim::Accepted => match check(&f.body).await {
            Ok(r) => r.err(),
            Err(e) => Some(e),
        },
        Claim::Refused => match check(&f.body).await {
            Ok(Ok(())) => Some(anyhow!("tagged refused, but the check accepts it")),
            Ok(Err(e)) => match f.shown.as_ref() {
                None => Some(anyhow!(
                    "tagged refused with no error transcript: the check refuses it as {e:#}"
                )),
                Some(shown) if !format!("{e:#}").contains(shown.as_str()) => {
                    Some(anyhow!("the page shows `{shown}`, the check says {e:#}"))
                }
                Some(_) => None,
            },
            Err(e) => Some(e),
        },
    };
    failed.map(|e| format!("{}: {e:#}", f.at))
}

/// A `cases` line is judged by its verdict and, when refused, its text.
#[tokio::test(flavor = "multi_thread")]
async fn cases_fences_judge_each_line() -> Result<()> {
    let failures = |body: &str| {
        let page = format!("```graphix,cases\n{body}\n```\n");
        async move {
            let mut fences = vec![];
            page_fences(Path::new("page.md"), &page, &mut fences);
            assert_eq!(fences.len(), 1);
            fence_failure(&fences[0]).await
        }
    };
    let good = "ok let x = 1; x + 1\n\nno \"does not contain\" let x: i64 = \"a\"; x";
    assert_eq!(failures(good).await, None);
    let accepted = failures("no \"anything\" let x = 1; x").await.expect("accepted");
    assert!(accepted.contains("the check accepts it"), "{accepted}");
    let refused = failures("ok let x: i64 = \"a\"; x").await.expect("refused");
    assert!(refused.contains("page.md:2:"), "{refused}");
    let other =
        failures("no \"cannot compare\" let x: i64 = \"a\"; x").await.expect("text");
    assert!(other.contains("the case says `cannot compare`"), "{other}");
    let parse = failures("ok let x = ;").await.expect("does not parse");
    assert!(parse.contains("page.md:2:"), "{parse}");
    let form = failures("yes let x = 1; x").await.expect("no such form");
    assert!(form.contains("a case is"), "{form}");
    Ok(())
}

/// Every `graphix,cases` fence in `design/*.md` holds against the check.
#[tokio::test(flavor = "multi_thread")]
async fn design_cases_check() -> Result<()> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../design");
    let mut fences = vec![];
    book_fences(&root, &mut fences)?;
    fences.retain(|f| matches!(Claim::of(&f.tag), Claim::Cases));
    assert!(
        fences.len() >= 9,
        "design docs look wrong: only {} cases fences",
        fences.len()
    );
    let failures: Vec<String> = stream::iter(fences.iter())
        .map(|f| case_failures(f))
        .buffer_unordered(8)
        .filter_map(|r| async move { r })
        .collect()
        .await;
    assert!(
        failures.is_empty(),
        "{} design cases fence(s) failed:\n{}",
        failures.len(),
        failures.join("\n")
    );
    Ok(())
}

/// Every claim the graphix-lang skill makes in a fence holds: the skill's
/// text is the test's only input, so the two cannot drift.
#[tokio::test(flavor = "multi_thread")]
async fn skill_fences_check() -> Result<()> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../ide/skills/graphix-lang");
    let mut fences = vec![];
    book_fences(&root, &mut fences)?;
    let cases =
        fences.iter().filter(|f| matches!(Claim::of(&f.tag), Claim::Cases)).count();
    assert!(cases >= 20, "the skill looks wrong: only {cases} cases fences");
    let failures: Vec<String> = stream::iter(fences.iter())
        .map(|f| fence_failure(f))
        .buffer_unordered(8)
        .filter_map(|r| async move { r })
        .collect()
        .await;
    assert!(
        failures.is_empty(),
        "{} skill fence(s) failed:\n{}",
        failures.len(),
        failures.join("\n")
    );
    Ok(())
}

/// Every ```graphix fence in the book holds what its tag claims
/// ([`Claim`]); an `{{#include}}` is checked where the file lives.
#[tokio::test(flavor = "multi_thread")]
async fn book_fences_check() -> Result<()> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../book/src");
    let mut fences = vec![];
    book_fences(&root, &mut fences)?;
    assert!(fences.len() >= 400, "book looks wrong: only {} fences", fences.len());
    let mut failures: Vec<String> = stream::iter(fences.iter())
        .filter(|f| std::future::ready(!f.body.contains("{{#include")))
        .map(|f| fence_failure(f))
        .buffer_unordered(8)
        .filter_map(|r| async move { r })
        .collect()
        .await;
    let mut page = None;
    let mut repl = None;
    for f in &fences {
        let setup = matches!(Claim::of(&f.tag), Claim::ReplSetup);
        if !setup
            && !(matches!(Claim::of(&f.tag), Claim::Accepted) && f.body.contains('〉'))
        {
            continue;
        }
        if page.as_ref() != Some(&f.page) {
            repl = Some(Repl::new().await?);
            page = Some(f.page.clone());
        }
        let repl = repl.as_mut().unwrap();
        let result = if setup {
            repl.input(&f.body).map(|_| ())
        } else {
            repl.transcript(&f.body)
        };
        if let Err(e) = result {
            failures.push(format!("{}: {e:#}", f.at));
        }
    }
    assert!(
        failures.is_empty(),
        "{} book fence(s) failed:\n{}",
        failures.len(),
        failures.join("\n")
    );
    Ok(())
}
