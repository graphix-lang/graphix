//! The debugger's service (`design/debugger.md`): a REPL attached to the
//! running program plus debugger commands, over any byte stream. Nothing
//! listens unless an embedder calls [`Debugger::serve`] or one of the
//! listeners, and the embedder makes the socket or the pipe, so who may
//! connect is its own business: a session reads every value, runs any
//! Graphix in the program and injects events.

mod client;
pub mod proto;

pub use client::Client;

use crate::rt::{
    CompExp, CompRes, GXHandle, ToGX,
    gx::debug::{
        Fired, Fused, Held, Logged, LoggedValue, Named, Op, Paused, State, Stop,
        Watching, Why, WriteErr, authored, held,
    },
};
use crate::{
    BindId, MINT_BASE, PrintFlag, SourcePosition,
    env::{Bind, Env},
    explain::{Because, Note, Reached},
    expr::{Expr, ExprId, ExprKind, ModPath, Origin, Source},
    format_with_flags,
    seek::{BindSource, BoundBy},
    typ::{Naked, TVal, Type},
};
use anyhow::{Context, Result, anyhow, bail};
use arcstr::{ArcStr, literal};
use compact_str::{CompactString, format_compact};
use log::warn;
use netidx_core::atomic_id;
use netidx_value::Value;
use parking_lot::Mutex;
use poolshark::local::LPooled;
use proto::{Command, Outcome, Reply, Request, Response, When};
use serde::{Deserialize, Serialize};
use smallvec::SmallVec;
use std::{
    cmp::Ordering,
    fmt::Write,
    path::{Path, PathBuf},
    time::Duration,
};
use tokio::{
    io::{AsyncBufReadExt, AsyncRead, AsyncWrite, AsyncWriteExt, BufReader},
    select,
    sync::mpsc::{self, Receiver, Sender},
};
use triomphe::Arc;

atomic_id!(SessionId);

/// The most bindings one answer lists.
const LISTED: usize = 512;
/// The most bindings one watch covers.
const WATCHED: usize = 64;
/// Maximum byte length of a single incoming JSON debugger line (including hello).
const MAX_LINE_BYTES: usize = 1024 * 1024;
/// Maximum queued runtime events per attached debugger session.
// CR claude for claude: [perf/medium] This bounds a session's queue by the number of
// events, but a `Fired::Watch` holds the live value, and so does the `Fired::Value` of
// what an eval shows. So a client that stops reading (a stopped terminal is enough)
// makes the program keep up to 2048 versions of what it watches until `WRITE_TIMEOUT`
// drops the session. A program that pushes to a 100k-element array every 5 ms grew from
// 310 MB to 2430 MB in 9 seconds, with a `watch rows` and with an `eval rows` alike; a
// client that reads keeps it near 320 MB. Keep only the newest waiting value of each
// watch and of the value shown. probe:
// design/review-2026-12-26/repro/x-debugger-log-memory.py (x-debugger-06)
const SESSION_EVENTS_CAP: usize = 2048;
/// Write timeout for sending a message to a debugger peer before disconnecting it.
const WRITE_TIMEOUT: Duration = Duration::from_secs(10);

/// Cancel-safe bounded newline-delimited UTF-8 reader.
struct BoundedLines<R> {
    reader: BufReader<R>,
    buf: Vec<u8>,
    max: usize,
}

impl<R: AsyncRead + Unpin> BoundedLines<R> {
    fn new(rd: R, max: usize) -> Self {
        Self { reader: BufReader::with_capacity(8192, rd), buf: Vec::new(), max }
    }

    async fn next_line(&mut self) -> Result<Option<String>> {
        loop {
            let avail = self.reader.fill_buf().await?;
            if avail.is_empty() {
                if self.buf.is_empty() {
                    return Ok(None);
                }
                if self.buf.last() == Some(&b'\r') {
                    self.buf.pop();
                }
                if self.buf.len() > self.max {
                    self.buf.clear();
                    bail!("debugger line exceeds maximum length of {} bytes", self.max);
                }
                let line = String::from_utf8(std::mem::take(&mut self.buf))
                    .context("debugger line is not valid UTF-8")?;
                return Ok(Some(line));
            }
            if let Some(pos) = avail.iter().position(|&b| b == b'\n') {
                let end = if pos > 0 && avail[pos - 1] == b'\r' { pos - 1 } else { pos };
                let strip_prev_cr = pos == 0 && self.buf.last() == Some(&b'\r');
                let line_len = self.buf.len() - usize::from(strip_prev_cr) + end;
                if line_len > self.max {
                    self.buf.clear();
                    self.reader.consume(pos + 1);
                    bail!("debugger line exceeds maximum length of {} bytes", self.max);
                }
                if strip_prev_cr {
                    self.buf.pop();
                }
                self.buf.extend_from_slice(&avail[..end]);
                self.reader.consume(pos + 1);
                let line = String::from_utf8(std::mem::take(&mut self.buf))
                    .context("debugger line is not valid UTF-8")?;
                return Ok(Some(line));
            }
            let max_pending = if avail.last() == Some(&b'\r') {
                self.max.saturating_add(1)
            } else {
                self.max
            };
            if self.buf.len() + avail.len() > max_pending {
                self.buf.clear();
                let n = avail.len();
                self.reader.consume(n);
                bail!("debugger line exceeds maximum length of {} bytes", self.max);
            }
            self.buf.extend_from_slice(avail);
            let n = avail.len();
            self.reader.consume(n);
        }
    }
}

/// How a session shows a type.
pub type ShowType = fn(&Type) -> CompactString;

fn show_type(typ: &Type) -> CompactString {
    format_with_flags(PrintFlag::DerefTVars, || format_compact!("{typ}"))
}

/// The debugger of one runtime. Cloning it is cheap; each connection it
/// serves is a session of its own.
pub struct Debugger {
    gx: GXHandle,
    show: ShowType,
    /// What its sessions' evals bound and declared, held so it lives as
    /// long as the debugger: a later session reads what an earlier one
    /// bound.
    kept: Arc<Mutex<Vec<CompExp>>>,
    /// What the embedder calls the program ([`Self::named`]).
    name: Option<ArcStr>,
}

impl Clone for Debugger {
    fn clone(&self) -> Self {
        Self {
            gx: self.gx.clone(),
            show: self.show,
            kept: self.kept.clone(),
            name: self.name.clone(),
        }
    }
}

impl Debugger {
    pub fn new(gx: GXHandle) -> Self {
        Self { gx, show: show_type, kept: Arc::new(Mutex::new(Vec::new())), name: None }
    }

    /// Say `name` of the program in each session's hello, beside its
    /// process id and directory: what a client tells it from the other
    /// programs on the machine by.
    pub fn named(self, name: ArcStr) -> Self {
        Self { name: Some(name), ..self }
    }

    /// Show types as `show` prints them.
    pub fn with_types(self, show: ShowType) -> Self {
        Self { show, ..self }
    }

    /// Serve one session over `stream` until the client closes it or the
    /// runtime ends. What it did outlives it: a hold, a watch, a break
    /// and what its evals bound are the program's, and the next session
    /// finds them. The value an eval shows ends with its session.
    pub async fn serve<S>(&self, stream: S) -> Result<()>
    where
        S: AsyncRead + AsyncWrite + Unpin,
    {
        let (rd, out) = tokio::io::split(stream);
        let mut lines = BoundedLines::new(rd, MAX_LINE_BYTES);
        let (tx, events) = mpsc::channel(SESSION_EVENTS_CAP);
        let attached = Attached { gx: self.gx.clone(), id: SessionId::new() };
        let cwd =
            std::env::current_dir().ok().map(|d| dunce::canonicalize(&d).unwrap_or(d));
        let program = proto::Program {
            pid: std::process::id(),
            cwd: cwd.map(|d| format_compact!("{}", d.display()).as_str().into()),
            name: self.name.clone(),
        };
        let mut session = Session {
            attached,
            joining: Some(tx),
            show: self.show,
            out,
            events,
            shown: None,
            kept: self.kept.clone(),
            made: 0,
            tokens: 0,
            waits: SmallVec::new(),
            env: Env::default(),
        };
        session.run(&mut lines, program).await
    }

    /// Serve every connection `listener` accepts, each a session, until
    /// the runtime ends.
    #[cfg(unix)]
    pub async fn listen_unix(&self, listener: tokio::net::UnixListener) -> Result<()> {
        loop {
            select! {
                _ = self.gx.0.tx.closed() => break Ok(()),
                conn = listener.accept() => {
                    // CR claude for claude: [bug/medium] An accept that fails for a
                    // passing reason, such as the program being out of file
                    // descriptors, ends this loop and drops the listener, so no session
                    // can attach again though the program runs on. If the program was
                    // paused it stays held for good, since nothing can send `continue`.
                    // Log the error, wait a moment and accept again; only the runtime
                    // closing should end the loop. `listen_pipe` has the same `?` on
                    // `connect` and on the next instance. probe:
                    // design/review-2026-12-26/repro/x-debugger-accept-error-ends-listener.py
                    // (x-debugger-03)
                    let (stream, _) = conn.context("accepting a debugger")?;
                    self.spawn(stream)
                }
            }
        }
    }

    /// Serve every client that connects to the pipe, each a session,
    /// until the runtime ends: `first` is the pipe's first instance and
    /// `next` makes each one after it.
    #[cfg(windows)]
    pub async fn listen_pipe(
        &self,
        first: tokio::net::windows::named_pipe::NamedPipeServer,
        mut next: impl FnMut() -> std::io::Result<
            tokio::net::windows::named_pipe::NamedPipeServer,
        >,
    ) -> Result<()> {
        let mut server = first;
        loop {
            select! {
                _ = self.gx.0.tx.closed() => break Ok(()),
                conn = server.connect() => {
                    conn.context("accepting a debugger")?;
                    let waiting = next().context("making the pipe's next instance")?;
                    self.spawn(std::mem::replace(&mut server, waiting))
                }
            }
        }
    }

    fn spawn<S>(&self, stream: S)
    where
        S: AsyncRead + AsyncWrite + Unpin + Send + 'static,
    {
        let this = self.clone();
        tokio::spawn(async move {
            if let Err(e) = this.serve(stream).await {
                warn!("a debugger session ended: {e:#}")
            }
        });
    }
}

/// A session the runtime knows of, detached when dropped.
struct Attached {
    gx: GXHandle,
    id: SessionId,
}

impl Attached {
    fn op(&self, op: Op) -> Result<()> {
        let sent = self.gx.0.tx.send(ToGX::Debug(op));
        sent.map_err(|_| self.gx.stopped("runtime is dead"))
    }
}

impl Drop for Attached {
    fn drop(&mut self) {
        let _ = self.op(Op::Detach { session: self.id });
    }
}

/// The value an `eval` shows: its last expression, where that has one,
/// and what its values print under. The next `eval` deletes it.
struct Shown {
    eval: u64,
    env: Env,
    expr: CompExp,
}

struct Session<W> {
    attached: Attached,
    /// Where the runtime will tell this session things, until its first
    /// request, which attaches it.
    joining: Option<Sender<Fired>>,
    show: ShowType,
    out: W,
    events: Receiver<Fired>,
    shown: Option<Shown>,
    /// What evals bound and declared ([`Debugger`]'s).
    kept: Arc<Mutex<Vec<CompExp>>>,
    /// The evals and watches numbered so far.
    made: u64,
    /// The cycles and holds waited for so far.
    tokens: u64,
    /// The `wait` requests not yet answered, each with the token of the
    /// hold it waits for. A wait does not block the session: the
    /// requests after it are served, so a `pause` can end it.
    waits: SmallVec<[(u64, u64); 1]>,
    /// The environment values print under: the last one a command read.
    env: Env,
}

/// A binding's id as a target writes it after `#`: a minted id by its
/// offset, one an image reserved by `r` and its number.
fn handle(id: BindId) -> CompactString {
    match id.inner().checked_sub(MINT_BASE) {
        Some(n) => format_compact!("{n}"),
        None => format_compact!("r{}", id.inner()),
    }
}

fn of_handle(h: &str) -> Option<u64> {
    match h.strip_prefix('r') {
        Some(n) => n.parse::<u64>().ok().filter(|n| *n < MINT_BASE),
        None => h.parse::<u64>().ok()?.checked_add(MINT_BASE),
    }
}

fn printed(env: &Env, typ: &Type, v: &Value) -> ArcStr {
    let mut s: LPooled<String> = LPooled::take();
    let _ = write!(s, "{}", TVal { env, typ, v });
    ArcStr::from(s.as_str())
}

fn file_of(ori: &Origin) -> Option<ArcStr> {
    match &ori.source {
        Source::File(p) => Some(format_compact!("{}", p.display()).as_str().into()),
        Source::Netidx(p) => Some(ArcStr::from(&**p)),
        Source::Vfs(m) => Some(m.clone()),
        Source::Program | Source::Unspecified => None,
    }
}

fn in_file(ori: &Origin, file: &str) -> bool {
    match &ori.source {
        Source::File(p) => p.ends_with(Path::new(file)),
        Source::Vfs(m) => m.as_str() == file,
        Source::Netidx(_) | Source::Program | Source::Unspecified => false,
    }
}

fn by_place(a: &Arc<Bind>, b: &Arc<Bind>) -> Ordering {
    let key = |b: &Arc<Bind>| (file_of(&b.ori), b.ori.load, b.pos, b.name.clone(), b.id);
    key(a).cmp(&key(b))
}

/// Whether two bindings are instances of one written binding.
fn same_place(a: &Arc<Bind>, b: &Arc<Bind>) -> bool {
    a.pos == b.pos
        && a.name == b.name
        && (Arc::ptr_eq(&a.ori, &b.ori) || *a.ori == *b.ori)
}

/// `file:line` or `file:line:column`, as a target writes a place.
fn place(target: &str) -> Option<(&str, i32, Option<i32>)> {
    let (head, last) = target.rsplit_once(':')?;
    let last = last.parse::<i32>().ok()?;
    let lined =
        head.rsplit_once(':').and_then(|(f, l)| Some((f, l.parse::<i32>().ok()?)));
    match lined {
        Some((file, line)) if !file.is_empty() => Some((file, line, Some(last))),
        _ if !head.is_empty() && !head.ends_with(':') => Some((head, last, None)),
        _ => None,
    }
}

/// The bindings `target` names (`proto::Command`), in place order.
fn resolve(env: &Env, target: &str) -> Result<LPooled<Vec<Arc<Bind>>>> {
    let target = target.trim();
    let mut found: LPooled<Vec<Arc<Bind>>> = LPooled::take();
    if let Some(n) = target.strip_prefix('#') {
        let id = of_handle(n).ok_or_else(|| anyhow!("#{n} is no binding's id"))?;
        let ided = env.by_id.iter().filter(|(b, _)| b.inner() == id);
        found.extend(ided.map(|(_, b)| b.clone()));
        if found.is_empty() {
            bail!("no binding has the id #{n}")
        }
    } else if let Some((file, line, column)) = place(target) {
        let at = |b: &Bind| {
            authored(env, b)
                && b.pos.line == line
                && column.is_none_or(|c| b.pos.column == c)
                && in_file(&b.ori, file)
        };
        found.extend(env.by_id.iter().map(|(_, b)| b).filter(|b| at(b)).cloned());
        if found.is_empty() {
            bail!(
                "no binding is introduced at {target} (inside fused code none is kept: \
                 `print` the place for the block's inputs and output)"
            )
        }
    } else {
        let name = ModPath::from_iter(target.split("::"));
        match env.lookup_bind(&ModPath::root(), &name) {
            Ok(Some((_, b))) => found.extend(env.by_id.get(&b.id).cloned()),
            Ok(None) | Err(_) => {
                let named = env.by_id.iter().map(|(_, b)| b);
                let named = named.filter(|b| b.name == target && authored(env, b));
                found.extend(named.cloned())
            }
        }
        if found.is_empty() {
            // CR claude for claude: [bug/low] A top-level `let b = a * 2` that fused is
            // refused here with `no binding is named b`, as a typo would be;
            // `--no-fusion` finds it. Say here too that fused code keeps no bindings.
            // The advice the branch for a place gives (print the place for the block)
            // is not enough on its own: in this program `print p.gx` answers with that
            // same advice and no block, since `fused_at` finds the file by a binding's
            // origin and a file that fused whole has none left. So name `--no-fusion`
            // as well, or let `fused_at` find the file without a binding. probe:
            // design/review-2026-12-26/repro/c-debug-fused-name-hint.sh (c-debug-10)
            bail!("no binding is named {target}")
        }
    }
    found.sort_by(by_place);
    Ok(found)
}

/// Whether `list` shows `b`: one the program's author wrote, in `scope`
/// (a module path or a file) where one is given.
fn listed(env: &Env, b: &Bind, scope: Option<&str>) -> bool {
    authored(env, b)
        && match scope {
            None => true,
            Some(s) if s.contains(['.', '/', '\\']) => in_file(&b.ori, s),
            Some(s) => {
                let module = ModPath::from_iter(s.split("::"));
                b.scope == module
                    || b.scope.starts_with(&*format_compact!("{}/", &**module))
            }
        }
}

/// The text of `spec` as its source wrote it, else as it prints.
fn written(spec: &Expr) -> ArcStr {
    let offset = |text: &str, at: SourcePosition| -> Option<usize> {
        let mut lines = text.split_inclusive('\n');
        let before: usize =
            lines.by_ref().take((at.line - 1).max(0) as usize).map(str::len).sum();
        let line = lines.next().unwrap_or("");
        let column = (at.column - 1).max(0) as usize;
        let within = line.char_indices().nth(column).map(|(i, _)| i);
        Some(before + within.or((column == line.chars().count()).then_some(line.len()))?)
    };
    let text = &spec.ori.text;
    // CR claude for claude: [bug/low] An expression restored from a session image has
    // no `end`, so on a cached run nothing is quoted as its source wrote it. `let h =
    // 0xff` is shown as `let h = 255`, a commented multi-line block becomes one line,
    // and a `let` in an `on` block is quoted with every statement after it on its line.
    // The first run quotes the same program correctly. The source text is in
    // `spec.ori`, and `seek::covering` already parses it again to place restored
    // expressions: where `end` is missing, take it from the parsed expression that
    // starts at `spec.pos` and equals `spec` (the test `Refs::seeks_inside` makes). For
    // what a lowering rewrote, which equals nothing in the source, take the one of the
    // same kind that starts there, and keep the present fallback where there is none or
    // more than one: kind alone is ambiguous, since in `a + b + c` both sums start at
    // `a`. Parse a file once per answer, not once per quote. Assert the quoted text
    // cold and from the image. probe:
    // design/review-2026-12-26/repro/t-image-debug-text.sh (t-image-02)
    let span = spec.end.get().and_then(|end| {
        let (from, to) = (offset(text, spec.pos)?, offset(text, end)?);
        text.get(from..to).filter(|s| !s.trim().is_empty())
    });
    // what a lowering rewrote keeps where it starts, not where it ends:
    // its line says more than its lowered form
    let line = || {
        let rest = text.get(offset(text, spec.pos)?..)?.lines().next()?;
        Some(rest.trim_end().trim_end_matches(';')).filter(|l| !l.is_empty())
    };
    match span {
        Some(s) => ArcStr::from(s.trim_end()),
        None => match spec.reads_lowered().then(line).flatten() {
            Some(l) => ArcStr::from(l),
            None => format_compact!("{spec}").as_str().into(),
        },
    }
}

/// Where an expression is written, and its text.
fn place_of(spec: &Expr) -> proto::Source {
    proto::Source { text: written(spec), line: spec.pos.line, column: spec.pos.column }
}

/// The statement step `step` of a seq runs, as written, where `binder`
/// is a `let` of a seq of `steps` statements.
fn seq_statement(binder: &Expr, step: usize, steps: usize) -> Option<ArcStr> {
    let ExprKind::Bind(b) = &binder.kind else { return None };
    let ExprKind::Seq(seq) = &b.value.kind else { return None };
    let stmt = seq.body.get(step).filter(|_| seq.body.len() == steps)?;
    Some(written(stmt))
}

fn source(s: &BindSource) -> proto::Source {
    proto::Source {
        text: written(&s.spec),
        line: s.spec.pos.line,
        column: s.spec.pos.column,
    }
}

impl<W: AsyncWrite + Unpin> Session<W> {
    async fn send<T: Serialize>(&mut self, msg: &T) -> Result<()> {
        self.send_within(msg, WRITE_TIMEOUT).await
    }

    async fn send_within<T: Serialize>(
        &mut self,
        msg: &T,
        limit: Duration,
    ) -> Result<()> {
        let mut line = serde_json::to_vec(msg)?;
        line.push(b'\n');
        tokio::time::timeout(limit, async {
            self.out.write_all(&line).await?;
            self.out.flush().await
        })
        .await
        .context("timed out writing to debugger client")??;
        Ok(())
    }

    async fn run<R: AsyncRead + Unpin>(
        &mut self,
        lines: &mut BoundedLines<R>,
        program: proto::Program,
    ) -> Result<()> {
        let ours = proto::Hello { graphix_debug: proto::VERSION, program: Some(program) };
        self.send(&ours).await?;
        let Some(hello) = lines.next_line().await? else { return Ok(()) };
        match serde_json::from_str::<proto::Hello>(&hello) {
            Ok(h) if h.graphix_debug == proto::VERSION => (),
            Ok(h) => bail!("the client speaks version {}", h.graphix_debug),
            Err(e) => bail!("the client's first line is no hello: {e}"),
        }
        loop {
            select! {
                line = lines.next_line() => match line? {
                    None => break Ok(()),
                    Some(line) if line.trim().is_empty() => (),
                    Some(line) => {
                        let response = match serde_json::from_str::<Request>(&line) {
                            Ok(req) => match self.asked(req.id, req.cmd).await {
                                // answered when what it waits for happens
                                Ok(None) => continue,
                                Ok(Some(reply)) => {
                                    Response { id: req.id, result: Outcome::Ok(reply) }
                                }
                                // a runtime that is gone says nothing useful
                                Err(_) if self.events.is_closed() => Response {
                                    id: req.id,
                                    result: Outcome::Err(literal!("the program has ended")),
                                },
                                Err(e) => Response {
                                    id: req.id,
                                    result: Outcome::Err(
                                        format_compact!("{e:#}").as_str().into(),
                                    ),
                                },
                            },
                            Err(e) => Response {
                                id: 0,
                                result: Outcome::Err(
                                    format_compact!("not a request: {e}").as_str().into(),
                                ),
                            },
                        };
                        self.send(&response).await?
                    }
                },
                fired = self.events.recv() => match fired {
                    // the runtime ended
                    None => break Ok(()),
                    Some(fired) => self.fired(fired).await?,
                },
            }
        }
    }

    async fn fired(&mut self, fired: Fired) -> Result<()> {
        let event = match fired {
            Fired::Value { expr, value } => match &self.shown {
                Some(s) if s.expr.id == expr => proto::Event::Value {
                    eval: s.eval,
                    value: printed(&s.env, &s.expr.typ, &value),
                },
                Some(_) | None => return Ok(()),
            },
            Fired::Cycled { .. } => return Ok(()),
            Fired::Held { token, cycle } => {
                let Some(i) = self.waits.iter().position(|(t, _)| *t == token) else {
                    return Ok(());
                };
                let (_, id) = self.waits.swap_remove(i);
                let result = Outcome::Ok(Reply::Paused { cycle });
                return self.send(&Response { id, result }).await;
            }
            Fired::Exited { token } => {
                let Some(i) = self.waits.iter().position(|(t, _)| *t == token) else {
                    return Ok(());
                };
                let (_, id) = self.waits.swap_remove(i);
                let result = Outcome::Err(literal!("the program has exited"));
                return self.send(&Response { id, result }).await;
            }
            Fired::Watch { watch, bind, cycle, value } => proto::Event::Fired {
                watch,
                binding: handle(bind.id()),
                name: bind.name().clone(),
                cycle,
                value: value.map(|v| printed(&self.env, &bind.typ, &v)),
            },
            Fired::Paused { cycle, by, delivered } => proto::Event::Paused {
                cycle,
                by: match by {
                    Paused::Asked => proto::Paused::Asked,
                    Paused::Stepped => proto::Paused::Stepped,
                    Paused::Break { watch } => proto::Paused::Break { watch },
                },
                delivered: delivered.as_ref().map(|l| self.cycle(l)),
            },
            Fired::Running => proto::Event::Running,
        };
        self.send(&event).await
    }

    fn cycle(&self, l: &Logged) -> proto::Cycle {
        let delivered = |(b, v): &(Named, Option<LoggedValue>)| proto::Delivered {
            binding: handle(b.id()),
            name: b.name().clone(),
            value: v.as_ref().map(|v| match v {
                LoggedValue::Scalar(v) => printed(&self.env, &b.typ, v),
                LoggedValue::Text(s) => s.clone(),
            }),
        };
        proto::Cycle {
            cycle: l.cycle,
            delivered: l.delivered.iter().map(delivered).collect(),
            more: l.more,
        }
    }

    fn binding(&self, h: &Held) -> proto::Binding {
        let b = &h.bind;
        proto::Binding {
            id: handle(b.id()),
            name: b.name().clone(),
            scope: format_compact!("{}", b.scope()).as_str().into(),
            file: file_of(b.ori()),
            line: b.pos().line,
            column: b.pos().column,
            typ: (self.show)(&b.typ).as_str().into(),
            value: h.value.as_ref().map(|v| printed(&self.env, &b.typ, v)),
            written: h.written,
            instances: 1,
        }
    }

    fn why(&self, w: &Why) -> proto::Why {
        let s = w.source.as_ref();
        let by = match s.map(|s| s.by) {
            Some(BoundBy::Param) => proto::BoundBy::Param,
            Some(BoundBy::Pattern { arm }) => proto::BoundBy::Pattern { arm: arm + 1 },
            Some(BoundBy::Let | BoundBy::Fused) | None => proto::BoundBy::Let,
        };
        // fused code is where the nothing starts only if nothing it
        // reads lacks a value
        let waits = w.reads.iter().any(|r| r.held.value.is_none());
        let because = |s: &BindSource| self.reasons(&s.because, &s.spec, waits);
        proto::Why {
            binding: self.binding(&w.held),
            source: s.map(source),
            by,
            calls: s
                .map(|s| s.path.iter().map(|c| place_of(c)).collect())
                .unwrap_or_default(),
            because: s.map(because).unwrap_or_default(),
            reads: w.reads.iter().map(|r| self.why(r)).collect(),
            again: w.again,
        }
    }

    /// What the nodes of `binder`'s value say, for a person: each note a
    /// sentence over the part it is about. `waits` where a binding it
    /// reads has no value, when fused code has nothing to add.
    fn reasons(
        &self,
        because: &[Because],
        binder: &Expr,
        waits: bool,
    ) -> Vec<proto::Reason> {
        let told = |b: &Because| match b {
            Because::Reads(_) => None,
            Because::Of { note: Note::Fused, .. } if waits => None,
            Because::Of { spec, note, parts } => {
                let (text, says) = self.says(spec, note, binder);
                let parts = self.reasons(parts, binder, waits);
                Some(proto::Reason { text, says, parts })
            }
        };
        because.iter().filter_map(told).collect()
    }

    /// The part a note is about, as written, and what the note says.
    fn says(&self, spec: &Expr, note: &Note, binder: &Expr) -> (Option<ArcStr>, ArcStr) {
        let own = (!spec.reads_lowered() && !spec.is_lowered()).then(|| written(spec));
        let s = |t: CompactString| ArcStr::from(t.as_str());
        match note {
            Note::Never => (None, literal!("`never()` never has a value")),
            Note::Fused => (
                own,
                literal!("the nothing starts inside fused code: --no-fusion shows where"),
            ),
            Note::Sample { held: true } => (own, literal!("its trigger has not fired")),
            Note::Sample { held: false } => {
                (own, literal!("what it samples has no value"))
            }
            Note::Dropped { value: Value::Null, .. } => {
                (own, literal!("its operand is null, which it strips"))
            }
            Note::Dropped { value, raised } => {
                let error = match value {
                    Value::Error(e) => format_compact!("{}", Naked(e)),
                    v => format_compact!("{}", Naked(v)),
                };
                let did = if *raised { "`?` raised" } else { "`$` dropped" };
                (own, s(format_compact!("{did} the error {error}")))
            }
            Note::Select { arg, arm, arms } => {
                let arg = arg.as_ref().map(|(v, typ)| printed(&self.env, typ, v));
                let pattern = match (&spec.kind, arm) {
                    (ExprKind::Select(sel), Some(i)) => {
                        sel.arms.get(*i).map(|(p, _)| match &p.type_predicate {
                            Some(t) => {
                                format_compact!(": {t} as {}", p.structure_predicate)
                            }
                            None => format_compact!(": {}", p.structure_predicate),
                        })
                    }
                    _ => None,
                };
                let pattern = pattern.unwrap_or_default();
                let says = match (arm, arg) {
                    (Some(i), Some(arg)) => format_compact!(
                        "the select holds arm {} of {arms}{pattern}; its argument was last \
                         {arg}",
                        i + 1
                    ),
                    (Some(i), None) => {
                        format_compact!(
                            "the select holds arm {} of {arms}{pattern}",
                            i + 1
                        )
                    }
                    (None, Some(arg)) => format_compact!(
                        "the select holds no arm; its argument was last {arg}"
                    ),
                    (None, None) => {
                        format_compact!("the select's argument has had no value")
                    }
                };
                (None, s(says))
            }
            Note::Seq { step: None, .. } => {
                (None, literal!("the seq is not running: it waits for its trigger"))
            }
            Note::Seq { step: Some(i), steps } => {
                let says = format_compact!("the seq is at step {} of {steps}", i + 1);
                (seq_statement(binder, *i, *steps), s(says))
            }
            Note::Call { called: Reached::Nothing, fresh: true, .. } => (
                None,
                literal!("the fresh block has not started: its event has not fired"),
            ),
            Note::Call { awaits: true, .. } => {
                (own, literal!("it waits for the next event"))
            }
            Note::Call { called: Reached::Nothing, .. } => {
                (own, literal!("the call has not been made"))
            }
            Note::Call { called: Reached::Function, .. } => {
                (own, literal!("in this call"))
            }
            Note::Call { called: Reached::BuiltIn, .. } => {
                (own, literal!("the call has given no value"))
            }
        }
    }

    fn fused(&self, f: &Fused) -> Option<proto::Fused> {
        let (typ, value) = f.source.fused.as_ref()?;
        Some(proto::Fused {
            source: source(&f.source),
            typ: (self.show)(typ).as_str().into(),
            value: value.as_ref().map(|v| printed(&self.env, typ, v)),
            inputs: f.inputs.iter().map(|h| self.binding(h)).collect(),
        })
    }

    /// The bindings `target` names as they stand, and the environment
    /// they are printed under.
    async fn held(&mut self, target: &str) -> Result<LPooled<Vec<Held>>> {
        let target = CompactString::from(target);
        let read = self.attached.gx.with_ctx(move |ctx| -> Result<_> {
            let binds = resolve(&ctx.env, &target)?;
            let held: LPooled<Vec<_>> =
                binds.iter().filter_map(|b| held(ctx, b)).collect();
            if held.is_empty() {
                bail!("the program has deleted what {target} names")
            }
            Ok((ctx.env.clone(), held))
        });
        let (env, held) = read.await??;
        self.env = env;
        Ok(held)
    }

    /// The one binding `target` names; where it names several, an error
    /// that lists them by id.
    async fn one(&mut self, target: &str) -> Result<Held> {
        let mut held = self.held(target).await?;
        if held.len() == 1 {
            return Ok(held.pop().unwrap());
        }
        let mut msg: LPooled<String> = LPooled::take();
        let _ =
            write!(msg, "{target} names {} bindings; name one by its id:", held.len());
        for h in held.iter().take(LISTED) {
            let b = self.binding(h);
            let file = b.file.as_deref().unwrap_or("");
            let _ =
                write!(msg, "\n  #{} {} at {file}:{}:{}", b.id, b.name, b.line, b.column);
            if let Some(v) = &b.value {
                let _ = write!(msg, " = {v}");
            }
        }
        bail!("{}", msg.as_str())
    }

    async fn compile(&mut self, text: ArcStr) -> Result<CompRes> {
        let gx = self.attached.gx.clone();
        let session = self.attached.id;
        gx.exec(|res| ToGX::Debug(Op::Eval { session, text, rt: gx.clone(), res }))
            .await?
    }

    /// A token no cycle or hold this session waited for has had.
    fn token(&mut self) -> u64 {
        self.tokens += 1;
        self.tokens
    }

    /// Wait until a cycle has run after every write and compile this
    /// session has asked for ([`Self::until_cycled`]).
    async fn cycled(&mut self, capture: Option<ExprId>) -> Result<(Option<Value>, bool)> {
        let token = self.token();
        self.attached.op(Op::Cycle { session: self.attached.id, token })?;
        self.until_cycled(token, capture).await
    }

    /// Wait for the cycle that answers `token`, passing on what happens
    /// meanwhile. Returns what `capture` last produced before it ended,
    /// and whether the program was held, so the cycle delivered nothing
    /// of its own.
    async fn until_cycled(
        &mut self,
        token: u64,
        capture: Option<ExprId>,
    ) -> Result<(Option<Value>, bool)> {
        let mut captured = None;
        loop {
            match self.events.recv().await {
                None => bail!("the runtime ended"),
                Some(Fired::Cycled { token: t, held }) if t == token => {
                    break Ok((captured, held));
                }
                Some(Fired::Exited { token: t }) if t == token => {
                    bail!("the program has exited")
                }
                Some(Fired::Value { expr, value }) if Some(expr) == capture => {
                    captured = Some(value)
                }
                Some(fired) => self.fired(fired).await?,
            }
        }
    }

    /// The value of the expression `text`, evaluated once against the
    /// program as it stands, its static type, how it prints, and the
    /// live `CompRes` keeping any temporary nodes/references alive.
    async fn eval_value(
        &mut self,
        text: ArcStr,
    ) -> Result<(Value, Type, ArcStr, CompRes)> {
        let res = self.compile(text).await?;
        // CR claude for claude: [bug/low] `output` says whether the shell displays an
        // expression, and it is false for a lambda, so `set g = |x: i64| -> i64 x *
        // 100` is refused with `a value is an expression`; the same function as the
        // last expression of a block is accepted and takes effect. Take any last
        // expression that has a value here, a lambda included. probe:
        // design/review-2026-12-26/repro/c-debug-set-lambda-refused.sh (c-debug-09)
        let Some(out) = res.exprs.last().filter(|e| e.output) else {
            bail!("a value is an expression")
        };
        let out_id = out.id;
        let out_typ = out.typ.clone();
        let (Some(v), _) = self.cycled(Some(out_id)).await? else {
            bail!("the expression has no value")
        };
        let shown = printed(&res.env, &out_typ, &v);
        Ok((v, out_typ, shown, res))
    }

    /// Watch the bindings `target` names; with `stop`, a break.
    async fn watch(&mut self, target: &str, stop: Option<Stop>) -> Result<Reply> {
        let held = self.held(target).await?;
        if held.len() > WATCHED {
            bail!("{target} names {} bindings, and a watch covers {WATCHED}", held.len())
        }
        let ids = held.iter().map(|h| h.bind.id()).collect();
        let gx = self.attached.gx.clone();
        let watch = gx.exec(|res| ToGX::Debug(Op::Watch { ids, stop, res })).await?;
        let bindings = held.iter().map(|h| self.binding(h)).collect();
        Ok(Reply::Watching { watch, bindings })
    }

    /// [`Self::command`], once the runtime knows the session: a client
    /// that only reads the hello, to see which program this is, costs
    /// the program nothing.
    async fn asked(&mut self, id: u64, cmd: Command) -> Result<Option<Reply>> {
        if let Some(events) = self.joining.take() {
            self.attached.op(Op::Attach { session: self.attached.id, events })?;
            self.env = self.attached.gx.get_env().await?
        }
        self.command(id, cmd).await
    }

    /// Answer `cmd`, the request `id`: `None` where the answer is sent
    /// later, when what it waits for happens.
    async fn command(&mut self, id: u64, cmd: Command) -> Result<Option<Reply>> {
        let gx = self.attached.gx.clone();
        let session = self.attached.id;
        let reply = match cmd {
            Command::Eval { text } => {
                let mut res = self.compile(text).await?;
                self.made += 1;
                let eval = self.made;
                self.env = res.env.clone();
                let Some(last) = res.exprs.pop() else {
                    self.shown = None;
                    return Ok(Some(Reply::Evaled { eval, typ: None }));
                };
                self.kept.lock().extend(res.exprs.drain(..));
                let typ = last.output.then(|| (self.show)(&last.typ).as_str().into());
                match last.output {
                    true => self.shown = Some(Shown { eval, env: res.env, expr: last }),
                    false => {
                        self.shown = None;
                        self.kept.lock().push(last)
                    }
                }
                self.cycled(None).await?;
                Ok(Reply::Evaled { eval, typ })
            }
            Command::Print { target } => {
                let held = match (self.held(&target).await, place(target.trim())) {
                    (Ok(held), _) => held,
                    (Err(e), None) => return Err(e),
                    (Err(e), Some((file, line, column))) => {
                        let file = PathBuf::from(file);
                        let ask =
                            |res| ToGX::Debug(Op::FusedAt { file, line, column, res });
                        let found = gx.exec(ask).await?;
                        let blocks: Vec<_> = found
                            .iter()
                            .take(LISTED)
                            .filter_map(|f| self.fused(f))
                            .collect();
                        return match blocks.is_empty() {
                            true => Err(e),
                            false => Ok(Some(Reply::Fused { blocks })),
                        };
                    }
                };
                let more = held.len().saturating_sub(LISTED);
                let bindings =
                    held.iter().take(LISTED).map(|h| self.binding(h)).collect();
                Ok(Reply::Bindings { bindings, more })
            }
            Command::List { scope } => {
                let read = gx.with_ctx(move |ctx| {
                    let binds = ctx.env.by_id.iter().map(|(_, b)| b);
                    let mut binds = binds
                        .filter(|b| listed(&ctx.env, b, scope.as_deref()))
                        .cloned()
                        .collect::<LPooled<Vec<_>>>();
                    binds.sort_by(by_place);
                    let mut rows: LPooled<Vec<(Held, usize)>> = LPooled::take();
                    let mut last: Option<&Arc<Bind>> = None;
                    for b in binds.iter() {
                        match (last, rows.last_mut()) {
                            (Some(l), Some((_, n))) if same_place(l, b) => *n += 1,
                            _ => match held(ctx, b) {
                                Some(h) => rows.push((h, 1)),
                                None => continue,
                            },
                        }
                        last = Some(b)
                    }
                    (ctx.env.clone(), rows)
                });
                let (env, rows) = read.await?;
                self.env = env;
                let more = rows.len().saturating_sub(LISTED);
                let row = |(h, n): &(Held, usize)| proto::Binding {
                    instances: *n,
                    ..self.binding(h)
                };
                let bindings = rows.iter().take(LISTED).map(row).collect();
                Ok(Reply::Bindings { bindings, more })
            }
            Command::Set { target, value } => {
                let h = self.one(&target).await?;
                let (v, src_typ, shown, keep) = self.eval_value(value).await?;
                drop(keep);
                let token = self.token();
                let res = gx
                    .exec(|res| {
                        ToGX::Debug(Op::Write {
                            session,
                            id: h.bind.id(),
                            v,
                            src_typ: Some(src_typ),
                            token,
                            res,
                        })
                    })
                    .await?;
                match res {
                    Ok(()) => (),
                    Err(WriteErr::Exited) => bail!("the program has exited"),
                    Err(WriteErr::Missing) => bail!("{} is gone", h.bind.name()),
                    Err(WriteErr::Mismatch(typ)) => {
                        let typ = (self.show)(&typ);
                        bail!("{shown} is not a {typ}: {} is not set", h.bind.name())
                    }
                }
                let (_, held) = self.until_cycled(token, None).await?;
                Ok(Reply::Set { binding: self.binding(&h), value: shown, held })
            }
            Command::Watch { target } => self.watch(&target, None).await,
            Command::Break { target, when } => {
                // CR claude for claude: [bug/low] `break n == 3.0` and `break n ==
                // "hello"` over an i64 are accepted though they can never be met: the
                // type of the value is not related to the binding's. The language
                // refuses the same comparison ("neither type holds the other, so the
                // two are never equal") and `set` refuses the value, but here the
                // program runs past 3 and a `wait` for the break never ends. Relate the
                // two types as the comparison's typecheck does and refuse with its
                // message. probe:
                // design/review-2026-12-26/repro/x-debugger-break-never-met.sh
                // (x-debugger-12)
                let stop = match when {
                    When::Value => Stop::Fires,
                    When::NoValue => Stop::NoValue,
                    // CR claude for claude: [bug/medium] The value's type is never
                    // checked against the bindings the break is on. With `i: i32`,
                    // `break i == 3` is accepted (3 is an i64) and never holds, though
                    // i passes 3 and `break i == i32:3` holds; the language refuses `i
                    // == 3`, and `set i = 3` is refused. Check the expression's type
                    // against each target's as `==` does, and refuse the break with
                    // that message where none of them can equal it. A name may stand
                    // for instances of several types (a generic function's local that
                    // is an i32 in one call and a string in another), so one target
                    // that cannot is no reason to refuse. probe:
                    // design/review-2026-12-26/repro/c-debug-break-type-mismatch.sh
                    // (c-debug-07)
                    When::Equals { value } => {
                        let (v, out_typ, shown, keep) = self.eval_value(value).await?;
                        let want = gx
                            .with_ctx(move |ctx| {
                                if out_typ.compares_refs(&ctx.env) {
                                    let control = ctx.control.clone();
                                    crate::with_control(&control, || {
                                        ctx.view().ref_targets(&out_typ, &v)
                                    })
                                } else {
                                    v
                                }
                            })
                            .await?;
                        drop(keep);
                        Stop::Equals { want, shown }
                    }
                };
                self.watch(&target, Some(stop)).await
            }
            Command::Pause => {
                let cycle =
                    gx.exec(|res| ToGX::Debug(Op::Pause { session, res })).await?;
                Ok(Reply::Paused { cycle })
            }
            Command::Wait => {
                let token = self.token();
                self.waits.push((token, id));
                self.attached.op(Op::WhenHeld { session, token })?;
                return Ok(None);
            }
            Command::Continue => {
                self.attached.op(Op::Continue { session })?;
                Ok(Reply::Running)
            }
            Command::Step { cycles } => {
                self.attached.op(Op::Step { session, cycles: cycles.unwrap_or(1) })?;
                Ok(Reply::Stepping)
            }
            Command::Cycles { last } => {
                let last = last.unwrap_or(10);
                let log = gx.exec(|res| ToGX::Debug(Op::Cycles { last, res })).await?;
                self.env = gx.get_env().await?;
                Ok(Reply::Cycles { cycles: log.iter().map(|l| self.cycle(l)).collect() })
            }
            Command::Unwatch { watch } => {
                match gx.exec(|res| ToGX::Debug(Op::Unwatch { watch, res })).await? {
                    true => Ok(Reply::Unwatched),
                    false => bail!("there is no watch {watch}"),
                }
            }
            Command::Why { target } => {
                let id = self.one(&target).await?.bind.id();
                let why = gx.exec(|res| ToGX::Debug(Op::Why { id, res })).await?;
                let why = why.ok_or_else(|| anyhow!("{target} is gone"))?;
                Ok(Reply::Why { why: self.why(&why) })
            }
            Command::Info => {
                let read = gx.with_ctx(|ctx| {
                    let rt = &ctx.rt;
                    let (cycle, timers, tasks) =
                        (rt.cycle, rt.timers.len(), rt.tasks.len());
                    // CR claude for claude: [bug/low] `info` reports
                    // `FusionStats::fused`, which counts the regions compiles have
                    // fused, as the program's fused blocks. A program restored from its
                    // session image compiles nothing, so every run after the first says
                    // `0 fused blocks` while its kernels run and `print` of a place
                    // inside one shows the block. An `eval` that fused also stays
                    // counted after the next `eval` replaced it. Count the fused nodes
                    // the program holds when `info` is asked: a `Refs` walk over the
                    // runtime's nodes in the answer to `Op::State` (rt/gx/debug.rs), as
                    // `fused_at` makes, since `with_ctx` does not see the nodes. Pin it
                    // cold and from the image. probe:
                    // design/review-2026-12-26/repro/t-image-info-fused-count.sh
                    // (t-image-01)
                    (cycle, ctx.env.by_id.len(), ctx.fusion.fused(), timers, tasks)
                });
                let (cycle, bindings, fused, timers, tasks) = read.await?;
                let State { sessions, held, stepping, watches } =
                    gx.exec(|res| ToGX::Debug(Op::State { res })).await?;
                self.env = gx.get_env().await?;
                let watching = |w: &Watching| proto::Watching {
                    watch: w.n,
                    binding: handle(w.bind.id()),
                    name: w.bind.name().clone(),
                    breaks: w.stop.as_ref().map(|s| match s {
                        Stop::Fires => When::Value,
                        Stop::NoValue => When::NoValue,
                        Stop::Equals { shown, .. } => {
                            When::Equals { value: shown.clone() }
                        }
                    }),
                };
                let info = proto::Info {
                    cycle,
                    bindings,
                    fused,
                    timers,
                    tasks,
                    sessions,
                    held,
                    stepping,
                    watching: watches.iter().map(watching).collect(),
                };
                Ok(Reply::Info { info })
            }
        };
        reply.map(Some)
    }
}

#[cfg(test)]
mod test;
