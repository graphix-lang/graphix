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
    scope::OnScope,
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
    on_scopes: Table<usize, OnScope>,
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
    /// Exclusive byte offset where the instance heap ends in the image.
    pub(crate) heap_end: Option<usize>,
    /// What each instance in the heap reads, its callees by instance.
    pub(crate) instance_refs: triomphe::Arc<InstanceRefsTable>,
    /// An instance is decoding at its site's first dispatch: the imaged
    /// sites in its body hold no reads yet (`CallSite::hold_imaged`).
    pub(crate) materializing: bool,
}

/// A handler chain is shared by every node under its catch, so each
/// handler is an object: written once, parent first, its counters pristine
/// before any cycle.
fn handler_chain_len(h: Option<&ErrorHandler>) -> usize {
    match h {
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
    handler_chain_len(Some(h))
}

pub(crate) fn handler_encode(
    h: &ErrorHandler,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    handler_chain_encode(Some(h), buf)
}

pub(crate) fn handler_decode(buf: &mut impl Buf) -> Result<ErrorHandler, PackError> {
    handler_chain_decode(buf)?.ok_or(PackError::InvalidFormat)
}

fn handler_chain_encode(
    h: Option<&ErrorHandler>,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    let Some(h) = h else {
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
            handler_chain_encode(h.parent_handler().as_ref(), buf)
        },
    )
}

fn handler_chain_decode(buf: &mut impl Buf) -> Result<Option<ErrorHandler>, PackError> {
    shared_decode(
        buf,
        |ord| built::<Foreign<ErrorHandler>>(ord).map(|Foreign(h)| Some(h)),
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
            let parent = handler_chain_decode(sub)?;
            let scope =
                DynScope::from_parts(parent, None, None).with_catch((bind, expr), kind);
            let h = scope.handler().expect("with_catch installs a handler");
            if sealed {
                h.seal()
            }
            if !enter(Foreign(h.clone()).into_obj())? {
                return Err(PackError::InvalidFormat);
            }
            Ok(Some(h))
        },
        |b| handler_chain_decode(b),
        |tag| match tag {
            ROOT => Ok(None),
            _ => Err(PackError::UnknownTag),
        },
    )
}

fn on_chain_encode(on: Option<&OnScope>, buf: &mut impl BufMut) -> Result<(), PackError> {
    let Some(on) = on else {
        buf.put_u8(ROOT);
        return Ok(());
    };
    let key = on.identity();
    object_encode(
        &key,
        |k| (*k, on.clone()),
        |e| &mut e.ext::<Compiled>().on_scopes,
        buf,
        |buf| {
            on.clock().encode(buf)?;
            on.parent_lexical().cloned().encode(buf)?;
            on_chain_encode(on.parent().as_ref(), buf)
        },
    )
}

fn on_chain_decode(buf: &mut impl Buf) -> Result<Option<OnScope>, PackError> {
    shared_decode(
        buf,
        |ord| built::<Foreign<OnScope>>(ord).map(|Foreign(on)| Some(on)),
        |sub| {
            let clock = Option::<BindId>::decode(sub)?;
            let parent_lexical = Option::<crate::expr::ModPath>::decode(sub)?;
            let parent = on_chain_decode(sub)?;
            let on = OnScope::with_clock(parent, clock, parent_lexical);
            if !enter(Foreign(on.clone()).into_obj())? {
                return Err(PackError::InvalidFormat);
            }
            Ok(Some(on))
        },
        |b| on_chain_decode(b),
        |tag| match tag {
            ROOT => Ok(None),
            _ => Err(PackError::UnknownTag),
        },
    )
}

fn dynscope_encode(scope: &DynScope, buf: &mut impl BufMut) -> Result<(), PackError> {
    handler_chain_encode(scope.handler().as_ref(), buf)?;
    on_chain_encode(scope.on_scope(), buf)?;
    scope.on_call().encode(buf)
}

fn dynscope_decode(buf: &mut impl Buf) -> Result<DynScope, PackError> {
    let handler = handler_chain_decode(buf)?;
    let on = on_chain_decode(buf)?;
    let on_call = Option::<BindId>::decode(buf)?;
    Ok(DynScope::from_parts(handler, on, on_call))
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
/// thread-local decoder when already inside one for the same image.
pub(crate) fn decode_lazy_with<T>(
    decoder: &sync::Weak<Mutex<ImageDecoder>>,
    f: impl FnOnce() -> Result<T, PackError>,
) -> Result<Option<T>, PackError> {
    if decoding(|d| d.shared().ptr_eq(decoder)).unwrap_or(false) {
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

impl ImagedSpec {
    fn try_get_arc(&self) -> Result<&Arc<Expr>, PackError> {
        if let Some(expr) = self.expr.get() {
            return Ok(expr);
        }
        let expr = match decode_lazy_with(&self.decoder, || expr_at(self.ord))? {
            Some(expr) => Arc::new(expr),
            None => return Err(PackError::InvalidFormat),
        };
        let _ = self.expr.set(expr);
        Ok(self.expr.get().expect("just initialized"))
    }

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
        let decoder = decoding(|d| d.has_object(ord).then(|| d.shared()))
            .flatten()
            .ok_or(PackError::InvalidFormat)?;
        Ok(Self::Imaged(Box::new(ImagedSpec { expr: OnceLock::new(), decoder, ord })))
    }

    pub(crate) fn try_get_arc(&self) -> Result<&Arc<Expr>, PackError> {
        match self {
            Self::Ready(e) => Ok(e),
            Self::Imaged(s) => s.try_get_arc(),
        }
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
