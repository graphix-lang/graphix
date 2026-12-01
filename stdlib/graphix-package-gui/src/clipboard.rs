use arcstr::ArcStr;
use bytes::Bytes;
use graphix_compiler::{ExecCtx, Rt, errf, image::ImageBuf};
use graphix_package_core::{CachedArgsAsync, CachedVals, EvalCachedAsync, ImageState};
use netidx::publisher::Value;
use netidx_core::pack::PackError;
use netidx_derive::{FromValue, IntoValue};
use parking_lot::Mutex;
use std::{fmt::Debug, marker::PhantomData, path::PathBuf};

/// Trait for individual clipboard operations, parameterizing the generic
/// [`ClipboardBuiltin`] wrapper.
pub(crate) trait ClipboardOp: Debug + Default + Send + Sync + 'static {
    const NAME: &str;
    type Args: Debug + Send + Sync + 'static;

    fn prepare(cached: &CachedVals) -> Option<Self::Args>;
    fn exec(args: Self::Args) -> Value;
}

/// Generic [`EvalCachedAsync`] impl wrapping any [`ClipboardOp`], each op
/// on a blocking thread.
#[derive(Debug, Default)]
pub(crate) struct ClipboardBuiltin<Op: ClipboardOp>(PhantomData<Op>);

impl<Op: ClipboardOp> EvalCachedAsync for ClipboardBuiltin<Op> {
    type Args = Op::Args;

    const NAME: &str = Op::NAME;

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Op::Args> {
        Op::prepare(cached)
    }

    fn eval(args: Op::Args) -> impl Future<Output = Value> + Send {
        async move {
            match tokio::task::spawn_blocking(move || Op::exec(args)).await {
                Ok(v) => v,
                Err(e) => errf!("ClipboardError", "spawn_blocking: {e}"),
            }
        }
    }
}

impl<Op: ClipboardOp> ImageState for ClipboardBuiltin<Op> {
    fn image_encode(&self, _buf: &mut ImageBuf) -> Result<(), PackError> {
        Ok(())
    }

    fn image_decode<R: Rt>(
        _ctx: &mut ExecCtx<'_, R>,
        _buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        Ok(Self(PhantomData))
    }
}

/// The process's clipboard, one instance for every call and the event
/// loop: on X11 the instance owns what was written, so dropping it after
/// each call would lose the text unless a clipboard manager took it.
static CLIPBOARD: Mutex<Option<arboard::Clipboard>> = parking_lot::const_mutex(None);

// CR claude for claude: [bug/high] The CLIPBOARD lock is held across `f(cb)`, so a read
// waiting on the clipboard's owner holds the process's only clipboard for the whole
// wait. arboard's X11 read waits up to 6 formats x 4 s; its Wayland read never times
// out. Every write builtin, the GUI thread's copy/paste (event_loop.rs `Clipboard`) and
// `release()` at process end wait behind it. With a frozen owner under Wayland the
// process never exits. Fix: keep the static only as a keep-alive and run each op on its
// own `arboard::Clipboard::new()`; X11 instances share arboard's global context, so a
// temporary one owns nothing. Also update UPSTREAM.md's wl-clipboard-rs entry, which
// says no such owner has been seen. probe:
// design/review-2026-11-16/repro/gui-core-clipboard-lock-wedges-exit.sh (gui-core-01)
pub(crate) fn clipboard<T>(
    f: impl FnOnce(&mut arboard::Clipboard) -> Result<T, arboard::Error>,
) -> Result<T, arboard::Error> {
    let mut cb = CLIPBOARD.lock();
    let cb = match &mut *cb {
        Some(cb) => cb,
        slot @ None => slot.insert(arboard::Clipboard::new()?),
    };
    f(cb)
}

/// Log a failure of the interface's clipboard, which has no caller to
/// answer; an empty clipboard is no failure. The builtins answer theirs.
pub(crate) fn report(e: &arboard::Error) {
    if !matches!(e, arboard::Error::ContentNotAvailable) {
        log::error!(target: graphix_compiler::FAILURE_TARGET, "clipboard: {e}")
    }
}

/// Drop the clipboard. On X11 the last instance's drop hands its selection
/// to the desktop's clipboard manager, so text copied survives the process;
/// under Wayland's data-control a thread of the process serves the copy,
/// and it outlives the process only where a clipboard manager took it.
pub(crate) fn release() {
    drop(CLIPBOARD.lock().take())
}

fn with_clipboard(
    f: impl FnOnce(&mut arboard::Clipboard) -> Result<Value, arboard::Error>,
) -> Value {
    clipboard(f).unwrap_or_else(|e| errf!("ClipboardError", "{e}"))
}

#[derive(Debug, Default)]
pub(crate) struct ReadTextOp;

impl ClipboardOp for ReadTextOp {
    type Args = ();

    const NAME: &str = crate::sig::gui_clipboard_read_text::NAME;

    fn prepare(cached: &CachedVals) -> Option<()> {
        cached.value(crate::sig::gui_clipboard_read_text::index::trigger)?;
        Some(())
    }

    fn exec((): ()) -> Value {
        with_clipboard(|cb| Ok(Value::from(cb.get_text()?)))
    }
}

pub(crate) type ReadText = CachedArgsAsync<ClipboardBuiltin<ReadTextOp>>;

#[derive(Debug, Default)]
pub(crate) struct WriteTextOp;

impl ClipboardOp for WriteTextOp {
    type Args = ArcStr;

    const NAME: &str = crate::sig::gui_clipboard_write_text::NAME;

    fn prepare(cached: &CachedVals) -> Option<ArcStr> {
        cached.get::<ArcStr>(crate::sig::gui_clipboard_write_text::index::text)
    }

    fn exec(text: ArcStr) -> Value {
        with_clipboard(|cb| {
            cb.set_text(text.to_string())?;
            Ok(Value::Null)
        })
    }
}

pub(crate) type WriteText = CachedArgsAsync<ClipboardBuiltin<WriteTextOp>>;

#[derive(Debug, Default)]
pub(crate) struct ReadImageOp;

impl ClipboardOp for ReadImageOp {
    type Args = ();

    const NAME: &str = crate::sig::gui_clipboard_read_image::NAME;

    fn prepare(cached: &CachedVals) -> Option<()> {
        cached.value(crate::sig::gui_clipboard_read_image::index::trigger)?;
        Some(())
    }

    fn exec((): ()) -> Value {
        with_clipboard(|cb| {
            let img = cb.get_image()?;
            Ok(image_to_value(img))
        })
    }
}

pub(crate) type ReadImage = CachedArgsAsync<ClipboardBuiltin<ReadImageOp>>;

#[derive(Debug)]
pub(crate) struct ImageArgs {
    pub(crate) width: usize,
    pub(crate) height: usize,
    pub(crate) pixels: Bytes,
}

#[derive(Debug, Default)]
pub(crate) struct WriteImageOp;

impl ClipboardOp for WriteImageOp {
    type Args = Result<ImageArgs, Value>;

    const NAME: &str = crate::sig::gui_clipboard_write_image::NAME;

    fn prepare(cached: &CachedVals) -> Option<Self::Args> {
        use crate::sig::gui_clipboard_write_image::index as a;
        Some(image_args_from_value(cached.value(a::image)?))
    }

    fn exec(args: Self::Args) -> Value {
        let args = match args {
            Ok(args) => args,
            Err(e) => return e,
        };
        with_clipboard(|cb| {
            let img = arboard::ImageData {
                width: args.width,
                height: args.height,
                bytes: std::borrow::Cow::Borrowed(&args.pixels),
            };
            cb.set_image(img)?;
            Ok(Value::Null)
        })
    }
}

pub(crate) type WriteImage = CachedArgsAsync<ClipboardBuiltin<WriteImageOp>>;

#[derive(Debug, Default)]
pub(crate) struct ReadHtmlOp;

impl ClipboardOp for ReadHtmlOp {
    type Args = ();

    const NAME: &str = crate::sig::gui_clipboard_read_html::NAME;

    fn prepare(cached: &CachedVals) -> Option<()> {
        cached.value(crate::sig::gui_clipboard_read_html::index::trigger)?;
        Some(())
    }

    fn exec((): ()) -> Value {
        with_clipboard(|cb| Ok(Value::from(cb.get().html()?)))
    }
}

pub(crate) type ReadHtml = CachedArgsAsync<ClipboardBuiltin<ReadHtmlOp>>;

#[derive(Debug)]
pub(crate) struct HtmlArgs {
    pub(crate) html: ArcStr,
    pub(crate) alt_text: ArcStr,
}

#[derive(Debug, Default)]
pub(crate) struct WriteHtmlOp;

impl ClipboardOp for WriteHtmlOp {
    type Args = HtmlArgs;

    const NAME: &str = crate::sig::gui_clipboard_write_html::NAME;

    fn prepare(cached: &CachedVals) -> Option<HtmlArgs> {
        use crate::sig::gui_clipboard_write_html::index as a;
        html_args_from_value(cached.value(a::content)?)
    }

    fn exec(args: HtmlArgs) -> Value {
        with_clipboard(|cb| {
            let html = args.html.to_string();
            let alt = args.alt_text.to_string();
            cb.set().html(html, Some(alt))?;
            Ok(Value::Null)
        })
    }
}

pub(crate) type WriteHtml = CachedArgsAsync<ClipboardBuiltin<WriteHtmlOp>>;

#[derive(Debug, Default)]
pub(crate) struct ReadFilesOp;

impl ClipboardOp for ReadFilesOp {
    type Args = ();

    const NAME: &str = crate::sig::gui_clipboard_read_files::NAME;

    fn prepare(cached: &CachedVals) -> Option<()> {
        cached.value(crate::sig::gui_clipboard_read_files::index::trigger)?;
        Some(())
    }

    fn exec((): ()) -> Value {
        with_clipboard(|cb| Ok(files_to_value(cb.get().file_list()?)))
    }
}

pub(crate) type ReadFiles = CachedArgsAsync<ClipboardBuiltin<ReadFilesOp>>;

#[derive(Debug, Default)]
pub(crate) struct WriteFilesOp;

impl ClipboardOp for WriteFilesOp {
    type Args = Vec<String>;

    const NAME: &str = crate::sig::gui_clipboard_write_files::NAME;

    fn prepare(cached: &CachedVals) -> Option<Vec<String>> {
        use crate::sig::gui_clipboard_write_files::index as a;
        file_list_from_value(cached.value(a::files)?)
    }

    fn exec(paths: Vec<String>) -> Value {
        with_clipboard(|cb| {
            let paths: Vec<PathBuf> = paths.iter().map(PathBuf::from).collect();
            cb.set().file_list(&paths)?;
            Ok(Value::Null)
        })
    }
}

pub(crate) type WriteFiles = CachedArgsAsync<ClipboardBuiltin<WriteFilesOp>>;

#[derive(Debug, Default)]
pub(crate) struct ClearOp;

impl ClipboardOp for ClearOp {
    type Args = ();

    const NAME: &str = crate::sig::gui_clipboard_clear::NAME;

    fn prepare(cached: &CachedVals) -> Option<()> {
        cached.value(crate::sig::gui_clipboard_clear::index::trigger)?;
        Some(())
    }

    fn exec((): ()) -> Value {
        with_clipboard(|cb| {
            cb.clear()?;
            Ok(Value::Null)
        })
    }
}

pub(crate) type Clear = CachedArgsAsync<ClipboardBuiltin<ClearOp>>;

#[derive(FromValue, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
struct ClipboardImage {
    width: u32,
    height: u32,
    pixels: Bytes,
}

pub(crate) fn image_to_value(img: arboard::ImageData<'_>) -> Value {
    ClipboardImage {
        width: img.width as u32,
        height: img.height as u32,
        pixels: Bytes::from(img.bytes.into_owned()),
    }
    .into()
}

pub(crate) fn image_args_from_value(v: &Value) -> Result<ImageArgs, Value> {
    let ClipboardImage { width, height, pixels } =
        v.clone().cast_to().map_err(|e| errf!("ClipboardError", "{e}"))?;
    crate::types::check_rgba(width, height, pixels.len())
        .map_err(|e| errf!("ClipboardError", "{e}"))?;
    Ok(ImageArgs { width: width as usize, height: height as usize, pixels })
}

pub(crate) fn html_args_from_value(v: &Value) -> Option<HtmlArgs> {
    #[derive(FromValue)]
    #[value(shape = "graphix_compiler::rep::GraphixShape")]
    struct Fields {
        html: ArcStr,
        alt_text: ArcStr,
    }
    let Fields { html, alt_text } = v.clone().cast_to().ok()?;
    Some(HtmlArgs { html, alt_text })
}

pub(crate) fn files_to_value(files: Vec<PathBuf>) -> Value {
    use netidx::protocol::valarray::ValArray;
    Value::Array(ValArray::from_iter(
        files.iter().map(|p| Value::from(p.display().to_string())),
    ))
}

pub(crate) fn file_list_from_value(v: &Value) -> Option<Vec<String>> {
    match v {
        Value::Array(a) => {
            let mut paths = Vec::with_capacity(a.len());
            for item in a.iter() {
                match item {
                    Value::String(s) => paths.push(s.to_string()),
                    _ => return None,
                }
            }
            Some(paths)
        }
        _ => None,
    }
}
