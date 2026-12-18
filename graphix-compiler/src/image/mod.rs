//! The compiler's part of an image: the handlers a `?` sees, kernel
//! signatures, body records, definitions' check tables and the instance
//! heap, kept in the session core ([`graphix_types::image`]) as its
//! extension.

pub(crate) mod defs;
pub mod nodes;
mod registration;

pub use graphix_types::image::*;
pub use nodes::{NOT_IMAGED, decode_node, decode_nodes, encode_nodes};
pub use registration::{
    JIT_ARENA_OOM, NOT_QUIESCENT, ProgramRoot, REGISTRATION_FORMAT, Registration,
};

use crate::{
    BindId, DynScope, ErrorHandler, FastCall, HandlerKind, LambdaInstanceId, Scope,
    expr::{Expr, ExprId},
    fusion::{
        emit::BodyRecord,
        kernel_abi::{ActivationLayout, KernelSig, SiteLeaf},
    },
    node::{
        callsite::InstanceRefsTable,
        lambda::{BodyShare, DefTable, SourceData},
    },
    typ::tvar::{InTask, TaskId},
};
use ahash::AHashMap;
use bytes::{Buf, BufMut};
use netidx_core::pack::{Pack, PackError};
use parking_lot::Mutex;
use std::{
    ops::Deref,
    sync::{self, OnceLock},
};
use triomphe::Arc;

/// A dynamic scope's tag for the root, beside [`REF`] and [`DEF`].
const ROOT: u8 = 2;

/// An instance body the eager part of the image skipped: written
/// after it, in the heap, at an offset the instance table records.
type Deferred = Box<dyn FnOnce(&mut ImageBuf) -> Result<(), PackError>>;

/// The compiler's objects in an encode session, and its instance heap.
#[derive(Default)]
pub(crate) struct Compiled {
    handlers: Table<usize, ErrorHandler>,
    /// Kernel signatures, slot-chain leaves, activation layouts and body
    /// records by `Arc`.
    pub(crate) kernel_sigs: Table<usize, triomphe::Arc<KernelSig>>,
    pub(crate) site_leaves: Table<usize, triomphe::Arc<SiteLeaf>>,
    pub(crate) layouts: Table<usize, triomphe::Arc<ActivationLayout>>,
    pub(crate) records: Table<usize, triomphe::Arc<BodyRecord>>,
    /// Definitions' check tables by `Arc`.
    pub(crate) def_tables: Table<usize, sync::Arc<DefTable>>,
    /// Definitions' source payloads (body, spec, enclosing) by `Arc`.
    pub(crate) def_sources: Table<usize, sync::Arc<SourceData>>,
    /// Definitions' body shares by `Arc`.
    pub(crate) body_shares: Table<usize, BodyShare>,
    /// Whether a call site writes its instance into the heap, for a
    /// first dispatch to decode, rather than inline.
    pub(crate) defer_instances: bool,
    pub(crate) deferred: Vec<(LambdaInstanceId, Deferred)>,
    pub(crate) instances: AHashMap<LambdaInstanceId, u64>,
    /// Every deferred instance's own reads and its callees, walked once
    /// however many sites write it.
    pub(crate) instance_refs: InstanceRefsTable,
}

impl SessionExt for Compiled {
    fn end_session(&mut self) {
        self.deferred.clear();
    }
}

/// What the compiler reads from a restored image beside its objects.
#[derive(Default)]
pub(crate) struct Restored {
    /// The builtins' fast fns by name, for a kernel constant's recipe.
    pub(crate) fastcalls: AHashMap<&'static str, FastCall>,
    /// The registered `Effect::Io(Some(_))` builtins supporting `BuiltIn::perform`.
    pub(crate) io_builtins: ahash::AHashSet<&'static str>,
    /// Where each instance written to the heap starts in the image.
    pub(crate) instances: AHashMap<LambdaInstanceId, u64>,
    /// What each instance in the heap reads, its callees by instance.
    pub(crate) instance_refs: triomphe::Arc<InstanceRefsTable>,
    /// An instance is decoding at its site's first dispatch: the imaged
    /// sites in its body hold no reads yet (`CallSite::hold_imaged`).
    pub(crate) materializing: bool,
}

/// A dynamic scope is the chain of handlers a `?` sees; each handler is
/// shared by every node under its catch, so it is an object: written
/// once, parent first, its counters pristine before any cycle.
fn dynscope_len(scope: &DynScope) -> usize {
    match scope.handler() {
        None => 1,
        Some(h) => {
            let key = h.identity();
            object_len(&key, |k| (*k, h.clone()), |e| &mut e.ext::<Compiled>().handlers)
        }
    }
}

/// A handler outside its scope (a catch's own, a `?`'s resolved one)
/// is the same object the scope codec shares.
pub(crate) fn handler_len(h: &ErrorHandler) -> usize {
    dynscope_len(&DynScope::from_handler(h.clone()))
}

pub(crate) fn handler_encode(
    h: &ErrorHandler,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    dynscope_encode(&DynScope::from_handler(h.clone()), buf)
}

pub(crate) fn handler_decode(buf: &mut impl Buf) -> Result<ErrorHandler, PackError> {
    dynscope_decode(buf)?.handler().ok_or(PackError::InvalidFormat)
}

fn dynscope_encode(scope: &DynScope, buf: &mut impl BufMut) -> Result<(), PackError> {
    let Some(h) = scope.handler() else {
        buf.put_u8(ROOT);
        return Ok(());
    };
    let key = h.identity();
    object_encode(
        &key,
        |k| (*k, h.clone()),
        |e| &mut e.ext::<Compiled>().handlers,
        buf,
        |buf| {
            if h.generation() != 0 || h.has_nested_errors() {
                return Err(PackError::Application(registration::NOT_QUIESCENT));
            }
            let (bind, expr) = h.id();
            bind.encode(buf)?;
            expr.encode(buf)?;
            buf.put_u8(match h.kind() {
                HandlerKind::Catch => 0,
                HandlerKind::Try => 1,
                HandlerKind::Machine => 2,
            });
            h.sealed().encode(buf)?;
            dynscope_encode(&h.parent(), buf)
        },
    )
}

fn dynscope_decode(buf: &mut impl Buf) -> Result<DynScope, PackError> {
    shared_decode(
        buf,
        |ord| {
            built::<Foreign<ErrorHandler>>(ord)
                .map(|Foreign(h)| DynScope::from_handler(h))
        },
        |sub| {
            let bind = BindId::decode(sub)?;
            let expr = ExprId::decode(sub)?;
            if !sub.has_remaining() {
                return Err(PackError::BufferShort);
            }
            let kind = match sub.get_u8() {
                0 => HandlerKind::Catch,
                1 => HandlerKind::Try,
                2 => HandlerKind::Machine,
                _ => return Err(PackError::UnknownTag),
            };
            let sealed = bool::decode(sub)?;
            let parent = dynscope_decode(sub)?;
            let scope = parent.with_catch((bind, expr), kind);
            let h = scope.handler().expect("with_catch installs a handler");
            if sealed {
                h.seal()
            }
            if !enter(Foreign(h).into_obj())? {
                return Err(PackError::InvalidFormat);
            }
            Ok(scope)
        },
        |b| dynscope_decode(b),
        |tag| match tag {
            ROOT => Ok(DynScope::root()),
            _ => Err(PackError::UnknownTag),
        },
    )
}

pub fn scope_encode(scope: &Scope, buf: &mut impl BufMut) -> Result<(), PackError> {
    // a load happens in a cycle, and an image is written before any
    if !scope.load.is_empty() {
        return Err(PackError::InvalidFormat);
    }
    scope.lexical.encode(buf)?;
    dynscope_encode(&scope.dynamic, buf)
}

pub fn scope_decode(buf: &mut impl Buf) -> Result<Scope, PackError> {
    let lexical = Pack::decode(buf)?;
    let dynamic = dynscope_decode(buf)?;
    Ok(Scope { lexical, dynamic, load: crate::env::ActiveLoads::default() })
}

/// Run `f` against `decoder` outside any compile task, reusing the active
/// thread-local decoder when already inside one.
pub(crate) fn decode_lazy_with<T>(
    decoder: &sync::Weak<Mutex<ImageDecoder>>,
    f: impl FnOnce() -> Result<T, PackError>,
) -> Result<Option<T>, PackError> {
    // restored cells belong to no compile task, whichever reads them
    let _task = InTask::enter(TaskId::OUTSIDE);
    if decoding(|_| ()).is_some() {
        return f().map(Some);
    }
    let Some(decoder) = decoder.upgrade() else {
        return Ok(None);
    };
    let mut dec = decoder.lock();
    DecodeImage::with(&mut dec, f).map(Some)
}

#[derive(Debug)]
pub(crate) struct ImagedSpec {
    expr: OnceLock<Arc<Expr>>,
    decoder: sync::Weak<Mutex<ImageDecoder>>,
    ord: u32,
}

// XCR claude for eric: [risk/low] `ImagedSpec::get_arc` decodes a restored node's spec
// on first use and, when the decode fails, logs an error and keeps `NOP` for good.
// Every later error message, `wrap!` context, debugger answer and `Update::spec` reader
// then sees a `nop` expression in place of the source, and program_image.md does not
// document the fallback. No failing decode was shown, and the image is checksummed at
// restore. To settle: rule whether a spec that fails to decode should fail the restore
// (the shell then runs cold) or stay a logged fallback, and document whichever holds.
// (runtime-43)
// 2026-12-17 gemini: Kept logged NOP fallback on lazy ImagedSpec::get_arc decode
// failure after seal verification and documented it in design/program_image.md.
// 2026-12-18 claude: Reviewed at 1ca0bc382. The fallback was kept and program_image.md
// documents it, but as harmless, and a `NOP` spec is more than a wrong message: code
// reads a spec to decide things. A dynamic module's load key is made from `spec.ori` and
// `spec.pos` (`Module::compile_source`, node/module/mod.rs:524, which I read); a
// reviewer also found static-callee holds keyed by the spec's id (node/bind.rs:1497,
// callees.rs:75) and a lambda's instance check looking its row up by `spec.id`
// (node/lambda/mod.rs:511). And `Ok(None)`, the decoder gone, returns `NOP` with no log.
// After the checksum a failed decode can only be a codec bug. The CR asked for a ruling
// and the fixer made one; it is Eric's to make. My recommendation: panic, as a link that
// fails does, since CLAUDE.md says 'never a partial image' and a wrong key is worse than
// a stop. The other choice is to keep the fallback and document what it changes.
// 2026-12-18 gemini: Eric ruled (2026-12-18) to panic on ImagedSpec::get_arc decode
// failure or dropped decoder rather than substituting NOP; updated ImagedSpec::get_arc
// and design/program_image.md.
impl ImagedSpec {
    fn get_arc(&self) -> &Arc<Expr> {
        self.expr.get_or_init(|| {
            match decode_lazy_with(&self.decoder, || expr_at(self.ord)) {
                Ok(Some(expr)) => Arc::new(expr),
                Ok(None) => panic!(
                    "restored node spec (ord {}) inspected after its image decoder dropped",
                    self.ord
                ),
                Err(e) => {
                    panic!("restored node spec (ord {}) did not decode: {e:?}", self.ord)
                }
            }
        })
    }
}

/// A node's source expression: held directly when compiled, or decoded
/// from its image ordinal on first inspection (`Update::spec`).
#[derive(Debug)]
pub(crate) enum LazySpec {
    Ready(Arc<Expr>),
    Imaged(Box<ImagedSpec>),
}

impl LazySpec {
    pub(crate) fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let ord = object_ref(buf)?;
        let decoder = decoding(|d| d.shared()).ok_or(PackError::InvalidFormat)?;
        Ok(Self::Imaged(Box::new(ImagedSpec { expr: OnceLock::new(), decoder, ord })))
    }

    pub(crate) fn get_arc(&self) -> &Arc<Expr> {
        match self {
            Self::Ready(e) => e,
            Self::Imaged(s) => s.get_arc(),
        }
    }

    pub(crate) fn id_if_loaded(&self) -> Option<ExprId> {
        match self {
            Self::Ready(e) => Some(e.id),
            Self::Imaged(s) => s.expr.get().map(|e| e.id),
        }
    }

    #[cfg(test)]
    pub(crate) fn is_loaded(&self) -> bool {
        match self {
            Self::Ready(_) => true,
            Self::Imaged(s) => s.expr.get().is_some(),
        }
    }
}

impl From<Arc<Expr>> for LazySpec {
    fn from(spec: Arc<Expr>) -> Self {
        Self::Ready(spec)
    }
}

impl Deref for LazySpec {
    type Target = Expr;

    fn deref(&self) -> &Expr {
        self.get_arc()
    }
}
