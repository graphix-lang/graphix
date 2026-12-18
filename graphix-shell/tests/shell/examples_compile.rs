//! Build every example program under `book/src/examples` and every
//! bench program against the full shell environment, as `graphix
//! --expand` does: checked, elaborated and fused, never run. And
//! check every ```graphix fence and REPL type readout written inline in the book.

use super::common;
use anyhow::{Context, Result, anyhow};
use arcstr::ArcStr;
use bytes::Bytes;
use compact_str::{CompactString, format_compact};
use futures::{StreamExt, stream};
use graphix_compiler::{
    CFlag,
    expr::{ExprKind, Load, Origin, parser},
    rt::{CompExp, GXConfig, GXEvent, GXHandle, GXRt, RegistrationImage},
};
use graphix_package::register_packages;
use graphix_package_core::testing::renumbered;
use graphix_shell::{CacheMode, Mode, ShellBuilder};
use poolshark::global::GPooled;
use std::{
    collections::HashSet,
    fs,
    path::{Path, PathBuf},
};
use tokio::sync::{OnceCell, mpsc, oneshot};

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
                .enable_flags(CFlag::ExpandSeq | CFlag::WarningsAreErrors)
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
/// its body, where it starts, for a `refused` fence followed by a
/// transcript of the refusal the transcript's last line, and for an
/// accepted script followed by a `$ graphix` output fence the expected
/// stdout lines.
struct Fence {
    page: PathBuf,
    at: String,
    line: usize,
    tag: String,
    body: String,
    shown: Option<String>,
    expected_output: Option<String>,
}

/// The fence a page is inside.
enum Open {
    Graphix(Fence),
    Other(String),
}

/// A transcript's error message: its last line without the cause's
/// number, if it shows an error.
fn shown_error(transcript: &str) -> Option<String> {
    if !transcript.contains("Error:") && !transcript.contains("error:") {
        return None;
    }
    let last = transcript.lines().rev().find(|l| !l.trim().is_empty())?.trim();
    let msg = last.split_once(": ").filter(|(n, _)| n.parse::<u32>().is_ok());
    Some(msg.map_or(last, |(_, m)| m).to_string())
}

/// Expected stdout lines from a non-error `$ graphix ...` output fence.
fn shown_output(transcript: &str) -> Option<String> {
    if transcript.contains("Error:") {
        return None;
    }
    let mut lines = transcript.lines();
    let first = lines.find(|l| !l.trim().is_empty())?;
    if !first.trim_start().starts_with("$ graphix") {
        return None;
    }
    let rest: Vec<&str> = lines.collect();
    Some(rest.join("\n").trim().to_string())
}

/// Error message shown under a refused REPL transcript line: either the
/// last `N: <msg>` line of a `Caused by:` block, or the text after
/// `error: ... ` / `error: ` with wrapped continuation lines joined.
fn shown_repl_error(lines: &[&str]) -> Option<String> {
    if lines.is_empty() {
        return None;
    }
    if lines.iter().any(|l| l.trim() == "Caused by:") {
        let joined = lines.join("\n");
        return shown_error(&joined);
    }
    let first = lines[0]
        .strip_prefix("error: ... ")
        .or_else(|| lines[0].strip_prefix("Error: ... "))
        .or_else(|| lines[0].strip_prefix("error: "))
        .or_else(|| lines[0].strip_prefix("Error: "))?;
    let mut msg = String::from(first.trim());
    for line in &lines[1..] {
        let trimmed = line.trim();
        if trimmed.is_empty() {
            break;
        }
        msg.push(' ');
        msg.push_str(trimmed);
    }
    Some(msg)
}

/// The ```graphix fences a page holds, in order, each with the error or
/// output transcript written after it, if any. When `bare` is `Some`,
/// every opening fence with no info string is recorded in it.
fn page_fences(
    page: &Path,
    text: &str,
    fences: &mut Vec<Fence>,
    mut bare: Option<&mut Vec<String>>,
) {
    let mut open: Option<Open> = None;
    let mut prev: Option<usize> = None;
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
                        expected_output: None,
                    }),
                    None => {
                        if line.trim_start_matches('`').trim().is_empty()
                            && let Some(bare) = bare.as_deref_mut()
                        {
                            bare.push(format!("{}:{}", page.display(), n + 1));
                        }
                        Open::Other(String::new())
                    }
                })
            }
            (Some(_), true) => match open.take() {
                Some(Open::Graphix(f)) => {
                    prev = Some(fences.len());
                    fences.push(f)
                }
                Some(Open::Other(body)) => {
                    if let Some(i) = prev.take() {
                        match Claim::of(&fences[i].tag) {
                            Claim::Refused => fences[i].shown = shown_error(&body),
                            Claim::Accepted
                                if !fences[i].body.contains('〉')
                                    && !fences[i].body.contains("{{#include") =>
                            {
                                fences[i].expected_output = shown_output(&body)
                            }
                            _ => (),
                        }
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

fn book_fences(
    dir: &Path,
    fences: &mut Vec<Fence>,
    mut bare: Option<&mut Vec<String>>,
) -> Result<()> {
    for e in fs::read_dir(dir).with_context(|| dir.display().to_string())? {
        let p = e?.path();
        if p.is_dir() {
            book_fences(&p, fences, bare.as_deref_mut())?;
        } else if p.extension().is_some_and(|x| x == "md") {
            let text = fs::read_to_string(&p)?;
            page_fences(&p, &text, fences, bare.as_deref_mut());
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

/// Full build (`CFlag::ExpandSeq`: check, elaborate and fuse) on `text`.
async fn check_expand(text: &str) -> Result<Result<()>> {
    parser::parse(Origin::unspecified(text))?;
    Ok(ShellBuilder::default()
        .cache(CacheMode::Off)
        .enable_flags(CFlag::ExpandSeq.into())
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

/// A paused runtime compiling REPL lines through `GX::compile` with the
/// shell's REPL flags (`CFlag::ReplaceImports`) and formatting `-:` with
/// `graphix_lsp::display_type`.
struct Repl {
    gx: GXHandle,
    _rx: mpsc::Receiver<GPooled<Vec<GXEvent>>>,
    held: Vec<CompExp>,
    output: Option<CompExp>,
}

async fn repl_root_image() -> Result<Bytes> {
    static IMAGE: OnceCell<Bytes> = OnceCell::const_new();
    IMAGE
        .get_or_try_init(|| async {
            let (tx, _rx) = mpsc::channel(1);
            let (image_tx, image_rx) = oneshot::channel();
            let mut ctx = GXRt::new_state()?;
            let packages = graphix_shell::stdlib_packages();
            let (resolver, root) =
                register_packages(&mut ctx, packages.iter().map(|p| &**p))?;
            GXConfig::builder(ctx, tx)
                .root(root)
                .resolvers(vec![resolver])
                .flags(CFlag::ReplaceImports | CFlag::FusionDisabled)
                .registration(RegistrationImage::save(image_tx))
                .build()?
                .compile()
                .await?;
            image_rx.await.context("REPL root compile sent no image")?
        })
        .await
        .cloned()
}

impl Repl {
    async fn new() -> Result<Self> {
        let image = repl_root_image().await?;
        let (tx, rx) = mpsc::channel(64);
        let mut ctx = GXRt::new_state()?;
        let packages = graphix_shell::stdlib_packages();
        let (resolver, root) =
            register_packages(&mut ctx, packages.iter().map(|p| &**p))?;
        let gx = GXConfig::builder(ctx, tx)
            .root(root)
            .resolvers(vec![resolver])
            .flags(CFlag::ReplaceImports | CFlag::FusionDisabled)
            .registration(RegistrationImage::load(image))
            .paused(true)
            .build()?
            .start()
            .await?;
        Ok(Self { gx, _rx: rx, held: Vec::new(), output: None })
    }

    async fn input(&mut self, text: &str) -> Result<CompactString> {
        // Release the previous displayed expression before compiling the next
        // input, matching `graphix-shell`'s REPL loop.
        self.output = None;
        let res = self.gx.compile(ArcStr::from(text)).await?;
        let mut exprs: Vec<CompExp> = res.exprs.into_iter().collect();
        let shown =
            exprs.last().map(|e| graphix_lsp::display_type(&e.typ)).unwrap_or_default();
        if exprs.last().is_some_and(|e| e.output) {
            self.output = exprs.pop();
        }
        self.held.extend(exprs);
        Ok(shown)
    }

    async fn transcript(&mut self, text: &str) -> Result<()> {
        let mut lines = text.lines().peekable();
        while let Some(line) = lines.next() {
            let Some(input) = line.strip_prefix('〉') else { continue };
            let mut shown = None;
            let mut error_lines = Vec::new();
            let mut in_error = false;
            while let Some(line) = lines.next_if(|l| !l.starts_with('〉')) {
                if let Some(typ) = line.strip_prefix("-:") {
                    shown = Some(typ.trim());
                }
                // a refusal's message, never a value that is an error
                if line.starts_with("Error: ") || line.starts_with("error: ") {
                    in_error = true;
                }
                if in_error {
                    error_lines.push(line);
                }
            }
            let expected_err = shown_repl_error(&error_lines);
            let result = self.input(input).await;
            if let Some(shown) = shown {
                let actual = result.with_context(|| format_compact!("input {input}"))?;
                anyhow::ensure!(
                    renumbered(&actual) == renumbered(shown),
                    "input {input}: the page shows -: {shown}, the check says -: {actual}"
                );
            } else if let Some(expected) = expected_err {
                match result {
                    Ok(_) => anyhow::bail!(
                        "input {input}: the page shows a refusal, but the check accepts it"
                    ),
                    Err(e) => {
                        let actual = format!("{e:#}");
                        anyhow::ensure!(
                            actual.contains(&expected),
                            "input {input}: the page shows `{expected}`, the check says {actual}"
                        );
                    }
                }
            } else {
                result.with_context(|| format_compact!("input {input}"))?;
            }
        }
        Ok(())
    }
}

impl Drop for Repl {
    fn drop(&mut self) {
        self.output = None;
        self.held.clear();
        self.gx.abort();
    }
}

#[tokio::test(flavor = "multi_thread")]
async fn transcript_type_readouts_are_checked() -> Result<()> {
    let mut repl = Repl::new().await?;
    repl.transcript("〉let x = 1\n〉x\n-: i64\n1\n").await?;
    // REPL sessions compile with CFlag::ReplaceImports, so replacing an import succeeds.
    repl.transcript("〉use array::len\n〉use str::len\n〉len(\"abc\")\n-: i64\n3\n")
        .await?;
    let error = repl.transcript("〉x\n-: string\n1\n").await.unwrap_err();
    assert!(error.to_string().contains("the page shows -: string"));
    let stale_err = repl
        .transcript("〉let bad: i64 = \"a\"\nerror: ... completely wrong reason\n")
        .await
        .unwrap_err();
    assert!(stale_err.to_string().contains("the page shows `completely wrong reason`"));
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
    page_fences(Path::new("page.md"), fence, &mut fences, None);
    assert_eq!(fences.len(), 1);
    let missing = fence_failure(&fences[0])
        .await
        .expect("a refused fence with no error transcript is reported");
    assert!(missing.contains("no error transcript"), "{missing}");

    let msg = check(body).await?.unwrap_err().root_cause().to_string();
    let page = format!(
        "{fence}\n```text\n$ graphix test.gx\nError: in file test.gx\n\nCaused by:\n    0: {msg}\n```\n"
    );
    let mut fences = vec![];
    page_fences(Path::new("page.md"), &page, &mut fences, None);
    assert_eq!(fences.len(), 1);
    assert_eq!(fences[0].shown.as_deref(), Some(msg.as_str()));
    assert_eq!(fence_failure(&fences[0]).await, None);

    let page = page.replace(msg.as_str(), "string does not contain i64");
    let mut fences = vec![];
    page_fences(Path::new("page.md"), &page, &mut fences, None);
    let stale = fence_failure(&fences[0]).await.expect("a stale transcript is reported");
    assert!(stale.contains("the page shows"), "{stale}");
    Ok(())
}

/// A line of inline code between triple backticks opens no fence, so the
/// fences after it pair as written, while a bare opening fence is reported.
#[test]
fn inline_code_opens_no_fence() {
    let page = "```(1, w, _)```\n\n```graphix,refused\nlet x: i64 = \"a\";\nx\n```\n\n\
                ```text\nError: in file test.gx\n    0: no\n```\n";
    let mut fences = vec![];
    let mut bare = vec![];
    page_fences(Path::new("page.md"), page, &mut fences, Some(&mut bare));
    assert_eq!(fences.len(), 1);
    assert!(bare.is_empty(), "{bare:?}");
    assert_eq!(fences[0].tag, ",refused");
    assert_eq!(fences[0].body, "let x: i64 = \"a\";\nx\n");
    assert_eq!(fences[0].shown.as_deref(), Some("no"));

    let untagged = "```\nlet x = 1\n```\n";
    page_fences(Path::new("page.md"), untagged, &mut fences, Some(&mut bare));
    assert_eq!(bare, ["page.md:1"]);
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
            Case::Accepted(program) => verdict(check_expand(program).await),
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
/// must hold what its tag says, a `refused` fence must show which
/// refusal, and a standalone script followed by a `$ graphix` output
/// fence must produce those printed lines.
async fn fence_failure(f: &Fence) -> Option<String> {
    let failed = match Claim::of(&f.tag) {
        Claim::Nothing => return None,
        Claim::Cases => return case_failures(f).await,
        Claim::Sig => parser::parse_sig(Origin::unspecified(&f.body)).err(),
        Claim::Fragment => parser::parse(Origin::unspecified(&f.body)).err(),
        Claim::ReplSetup => return None,
        Claim::Accepted if f.body.contains('〉') => return None,
        Claim::Accepted => match check(&f.body).await {
            Ok(Ok(())) => match f.expected_output.as_deref() {
                Some(expected) if !f.body.contains("sys::net::") => {
                    let produces_output = parser::parse(Origin::unspecified(&f.body))
                        .ok()
                        .and_then(|es| es.last().cloned())
                        .is_some_and(|e| !matches!(e.kind, ExprKind::Bind(_)));
                    if !produces_output {
                        None
                    } else {
                        let wrapped = format!(
                            "let book_out = {{\nnull;\n{}\n}};\n\
                             sys::exit(sys::time::after_idle(duration: 100.ms, any(book_out ~ 0, 0)));\n\
                             book_out\n",
                            f.body
                        );
                        let ran = tokio::task::spawn_blocking(move || {
                            let dir = tempfile::tempdir().expect("tempdir");
                            common::graphix(dir.path(), &wrapped, &["--no-cache"], &[])
                        })
                        .await
                        .expect("graphix task");
                        if !ran.status.success() {
                            Some(anyhow!(
                                "script exited with {}: {}",
                                ran.status,
                                ran.stderr.trim()
                            ))
                        } else if ran.stdout.trim() != expected.trim() {
                            Some(anyhow!(
                                "output mismatch:\n  page shows:\n{}\n  graphix printed:\n{}",
                                expected.trim(),
                                ran.stdout.trim()
                            ))
                        } else {
                            None
                        }
                    }
                }
                _ => None,
            },
            Ok(Err(e)) => Some(e),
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
            page_fences(Path::new("page.md"), &page, &mut fences, None);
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
    book_fences(&root, &mut fences, None)?;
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
    book_fences(&root, &mut fences, None)?;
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
/// ([`Claim`]), and every opening fence carries an info string; an
/// `{{#include}}` is checked where the file lives.
#[tokio::test(flavor = "multi_thread")]
async fn book_fences_check() -> Result<()> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../book/src");
    let mut fences = vec![];
    let mut bare = vec![];
    book_fences(&root, &mut fences, Some(&mut bare))?;
    assert!(fences.len() >= 400, "book looks wrong: only {} fences", fences.len());
    let mut failures: Vec<String> = bare
        .into_iter()
        .map(|at| format!("{at}: opening ``` fence has no info string"))
        .collect();
    failures.extend(
        stream::iter(fences.iter())
            .filter(|f| std::future::ready(!f.body.contains("{{#include")))
            .map(|f| fence_failure(f))
            .buffer_unordered(8)
            .filter_map(|r| async move { r })
            .collect::<Vec<_>>()
            .await,
    );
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
            repl.input(&f.body).await.map(|_| ())
        } else {
            repl.transcript(&f.body).await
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

/// Inferred functions that match an unannotated parameter or apply a
/// parameter to itself show the types and bounds the check enforces.
#[tokio::test(flavor = "multi_thread")]
async fn inferred_select_and_self_apply_repl_transcript() -> Result<()> {
    let mut repl = Repl::new().await?;
    repl.transcript(
        r#"
〉let k = |s| select s { `A(w) => w + 1, `B(v) => v }
-: fn(s: [`A(i64), `B('a)]) -> [i64, 'a]
〉let t = |s| select s { (a, b) => a }
-: fn(s: ('a, 'b)) -> 'a
〉let i = |s| select s { `B(v) => v }
-: fn(s: `B('a)) -> 'a
〉let area = |s| select s { `Circle(r) => 3.14 * r * r, `Rect(w, h) => w * h }
-: fn<'a: Number + Singleton>(s: [`Circle(f64), `Rect('a, 'a)]) -> [f64, 'a]
〉let self_apply = |x| x(x)
-: fn<'a: fn('a) -> 'b>(x: 'a) -> 'b
"#,
    )
    .await
}
