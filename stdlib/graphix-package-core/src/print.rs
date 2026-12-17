use crate::seam_value;
use anyhow::Result;
use bytes::{Buf, BufMut};
use graphix_compiler::{
    Apply, BuiltIn, CompileCtx, ExecCtx, IoSite, Node, Scope, Tag, TagValue,
    effects::{Effect, IoCall},
    expr::{Expr, ExprId},
    image::ImageBuf,
    node::coretraits,
    rep,
    typ::{FnType, TVal, Type},
};
use netidx::subscriber::Value;
use netidx_core::pack::{Pack, PackError};
use netidx_value::FromValue;
use poolshark::local::LPooled;
use std::fmt::Write;

/// Print-capture sink, seeded into `ctx.libstate` by harnesses. When
/// present, `print`/`println`/`dbg` Stdout and Stderr output appends
/// here (exactly the bytes the stream would receive) instead of the
/// process streams. Log destinations are unaffected.
#[derive(Debug, Default, Clone)]
pub struct PrintSink(triomphe::Arc<parking_lot::Mutex<SinkBuf>>);

/// Every captured write, with the cycle that made it, in the order made.
#[derive(Debug, Default)]
struct SinkBuf(Vec<(u64, String)>);

impl PrintSink {
    fn push(&self, cycle: u64, line: &str, suffix: &str) {
        let mut text = String::with_capacity(line.len() + suffix.len());
        text.push_str(line);
        text.push_str(suffix);
        self.0.lock().0.push((cycle, text));
    }

    /// Take the captured text, leaving the sink empty.
    pub fn take(&self) -> String {
        self.0.lock().0.drain(..).map(|(_, t)| t).collect()
    }

    /// Take the writes made in cycles up to and including `cycle`, one
    /// entry a print call; later writes stay in the sink.
    pub fn take_through(&self, cycle: u64) -> Vec<(u64, String)> {
        let mut b = self.0.lock();
        let keep = b.0.iter().position(|(c, _)| *c > cycle).unwrap_or(b.0.len());
        b.0.drain(..keep).collect()
    }
}

#[derive(Debug, Clone, Copy, netidx_derive::FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum Level {
    Trace,
    Debug,
    Info,
    Warn,
    Error,
}

#[derive(Debug, Clone, Copy)]
enum LogDest {
    Stdout,
    Stderr,
    Log(Level),
}

impl Pack for LogDest {
    fn encoded_len(&self) -> usize {
        1
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        buf.put_u8(match self {
            Self::Stdout => 0,
            Self::Stderr => 1,
            Self::Log(Level::Trace) => 2,
            Self::Log(Level::Debug) => 3,
            Self::Log(Level::Info) => 4,
            Self::Log(Level::Warn) => 5,
            Self::Log(Level::Error) => 6,
        });
        Ok(())
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        if !buf.has_remaining() {
            return Err(PackError::BufferShort);
        }
        Ok(match buf.get_u8() {
            0 => Self::Stdout,
            1 => Self::Stderr,
            2 => Self::Log(Level::Trace),
            3 => Self::Log(Level::Debug),
            4 => Self::Log(Level::Info),
            5 => Self::Log(Level::Warn),
            6 => Self::Log(Level::Error),
            _ => return Err(PackError::UnknownTag),
        })
    }
}

impl FromValue for LogDest {
    fn from_value(v: Value) -> Result<Self> {
        match rep::read_variant(&v).map(|(tag, p)| (tag.as_str(), p.elems().len())) {
            Some(("Stdout", 0)) => Ok(Self::Stdout),
            Some(("Stderr", 0)) => Ok(Self::Stderr),
            _ => Ok(Self::Log(v.cast_to()?)),
        }
    }
}

/// The four printers. Each writes a line to `#dest` at every fire of its
/// message, and fused, through the same [`Printer::emit`] after its
/// kernel's run.
#[derive(Debug, Clone, Copy)]
enum Printer {
    Dbg,
    Log,
    Print,
    Println,
}

impl Printer {
    fn default_dest(self) -> LogDest {
        match self {
            Self::Dbg => LogDest::Stderr,
            Self::Log | Self::Print | Self::Println => LogDest::Stdout,
        }
    }

    /// The call's value: dbg's is its message, the others' null.
    fn result(self, v: &Value) -> Value {
        match self {
            Self::Dbg => v.clone(),
            Self::Log | Self::Print | Self::Println => Value::Null,
        }
    }

    fn emit(
        self,
        ctx: &mut ExecCtx<'_>,
        dest: LogDest,
        arg: &Expr,
        typ: &Type,
        v: &Value,
    ) {
        let mut line: LPooled<String> = LPooled::take();
        match self {
            // a lowering's rewrite of the argument is not what was written
            Self::Dbg if arg.mentions_lowered() => write!(line, "{} dbg: ", arg.pos),
            Self::Dbg => write!(line, "{} dbg({arg}): ", arg.pos),
            Self::Log => write!(line, "{}: ", arg.pos),
            Self::Print | Self::Println => Ok(()),
        }
        .unwrap();
        coretraits::with_display_hooks(ctx, |env| {
            match (self, v) {
                (Self::Print | Self::Println, Value::String(s)) => write!(line, "{s}"),
                (_, v) => write!(line, "{}", TVal { env, typ, v }),
            }
            .unwrap()
        });
        let suffix = match self {
            Self::Print => "",
            Self::Dbg | Self::Log | Self::Println => "\n",
        };
        emit_line(ctx, dest, &line, suffix)
    }

    /// A fused call's effect: the `#dest` and message its kernel queued.
    fn perform(self, ctx: &mut ExecCtx<'_>, site: &IoSite, dest: &Value, msg: &Value) {
        let dest = dest.clone().cast_to::<LogDest>().unwrap_or(self.default_dest());
        self.emit(ctx, dest, &site.arg, site.typ(), msg)
    }
}

fn dbg_result(args: &[Value]) -> Option<Value> {
    Some(args[crate::sig::core_dbg::index::v].clone())
}

fn null_result(_: &[Value]) -> Option<Value> {
    Some(Value::Null)
}

/// A printer's application, `#dest` its argument `DEST` and the message
/// its argument `MSG`. A bottom argument bottoms the call, and its tag is
/// the message's: the kernel's fast call reads `#dest` as stale.
#[derive(Debug)]
struct PrintCall<const DEST: usize, const MSG: usize> {
    printer: Printer,
    dest: LogDest,
    out: TagValue,
}

impl<const DEST: usize, const MSG: usize> PrintCall<DEST, MSG> {
    fn with(printer: Printer, dest: LogDest) -> Self {
        PrintCall { printer, dest, out: TagValue::phantom() }
    }
}

impl<const DEST: usize, const MSG: usize> Apply for PrintCall<DEST, MSG> {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.dest.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let dest = from[DEST].update(ctx);
        let dest_tag = dest.tag();
        if let Some(d) =
            seam_value(dest).and_then(|tv| tv.value_cloned().cast_to::<LogDest>().ok())
        {
            self.dest = d;
        }
        let msg = from[MSG].update(ctx);
        let msg_tag = msg.tag();
        let v = match seam_value(msg) {
            Some(tv) if !dest_tag.is_bottom() => tv.value_cloned(),
            _ => {
                let btag =
                    if dest_tag.is_bottom() { msg_tag.join(dest_tag) } else { msg_tag };
                return self.out.set_bottom_as(btag);
            }
        };
        if msg_tag.is_fired() {
            self.printer.emit(ctx, self.dest, from[MSG].spec(), from[MSG].typ(), &v);
        }
        let out_tag = if msg_tag.is_fired() {
            msg_tag
        } else {
            Tag::STALE
                .moved_if(msg_tag.moved() || dest_tag.triggers() || dest_tag.moved())
        };
        self.out.set(TagValue::tagged(self.printer.result(&v), out_tag))
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}
}

/// Where a print builtin's output goes this cycle, and the line it
/// writes there.
fn emit_line(ctx: &mut ExecCtx<'_>, dest: LogDest, line: &str, suffix: &str) {
    use std::io::Write;
    let sink = match dest {
        LogDest::Stdout | LogDest::Stderr => ctx.libstate.get::<PrintSink>(),
        LogDest::Log(_) => None,
    };
    match (dest, sink) {
        (LogDest::Stdout | LogDest::Stderr, Some(sink)) => {
            sink.push(ctx.rt.cycle(), line, suffix)
        }
        // a reader that has gone takes nothing, and the program goes on
        (LogDest::Stdout, None) => {
            let mut out = std::io::stdout().lock();
            let _ = write!(out, "{line}{suffix}");
            if !suffix.ends_with('\n') && !line.ends_with('\n') {
                let _ = out.flush();
            }
        }
        (LogDest::Stderr, None) => {
            let _ = write!(std::io::stderr().lock(), "{line}{suffix}");
        }
        (LogDest::Log(lvl), _) => match lvl {
            Level::Trace => log::trace!("{line}"),
            Level::Debug => log::debug!("{line}"),
            Level::Info => log::info!("{line}"),
            Level::Warn => log::warn!("{line}"),
            Level::Error => log::error!("{line}"),
        },
    }
}

/// The printer builtin `$sig`, its message the parameter `$msg`.
macro_rules! printer {
    ($type:ident, $sig:ident, $msg:ident, $printer:expr, $result:ident, $diagnostic:literal) => {
        pub(crate) struct $type;

        impl $type {
            const DEST: usize = crate::sig::$sig::index::dest;
            const MSG: usize = crate::sig::$sig::index::$msg;
        }

        impl BuiltIn for $type {
            const EFFECT: Effect = Effect::Io(Some(IoCall {
                result: $result,
                trigger: Self::MSG,
                diagnostic: $diagnostic,
            }));
            const NAME: &str = crate::sig::$sig::NAME;

            fn init<'a, 'b, 'c, 'd>(
                _ctx: &'a mut CompileCtx,
                _typ: &'a FnType,
                _resolved: Option<&'d FnType>,
                _scope: &'b Scope,
                _from: &'c [Node],
                _top_id: ExprId,
            ) -> Result<Box<dyn Apply>> {
                let printer = $printer;
                let dest = printer.default_dest();
                Ok(Box::new(PrintCall::<{ $type::DEST }, { $type::MSG }>::with(
                    printer, dest,
                )))
            }

            fn image_decode(
                _ctx: &mut ExecCtx<'_>,
                from: &[Node],
                buf: &mut &[u8],
            ) -> Result<Box<dyn Apply>, PackError> {
                if from.len() != crate::sig::$sig::ARITY {
                    return Err(PackError::InvalidFormat);
                }
                let dest = LogDest::decode(buf)?;
                Ok(Box::new(PrintCall::<{ $type::DEST }, { $type::MSG }>::with(
                    $printer, dest,
                )))
            }

            fn perform(ctx: &mut ExecCtx<'_>, site: &IoSite, args: &[Value]) {
                $printer.perform(ctx, site, &args[Self::DEST], &args[Self::MSG])
            }
        }
    };
}

printer!(Dbg, core_dbg, v, Printer::Dbg, dbg_result, true);
printer!(Log, core_log, msg, Printer::Log, null_result, false);
printer!(Print, core_print, msg, Printer::Print, null_result, false);
printer!(Println, core_println, msg, Printer::Println, null_result, false);
