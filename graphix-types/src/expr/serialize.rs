//! Binary serialization of the module AST, so a package deserializes its
//! AST at load instead of re-parsing its `.gx` source.
//!
//! The codec is netidx [`Pack`]; most AST types derive it. This module
//! holds `Expr`'s hand-written impl, the per-module decode setup and the
//! `pack_module`/`unpack_module` (and `_sig`) entry points; `TVar`'s and
//! `FnType`'s live beside their types, `AbstractId`'s is `uuid_id_codec!`.
//!
//! Every blob starts with the magic and the writing graphix-types'
//! version, and a reader of another version refuses it: a package's
//! AST-packing build-dependency and its compiler resolve separately.

use crate::{
    SourcePosition,
    expr::{
        Decorations, Expr, ExprId, ExprKind, NOP, Origin, OriginScope, Sig, SigItem,
        VfsEntry, get_origin,
    },
    image,
    profile::{self, Phase},
};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use bytes::{Buf, BufMut, Bytes, BytesMut};
use netidx_core::{
    pack::{self, Pack, PackError},
    path::Path,
};
use poolshark::local::LPooled;
use std::cell::Cell;
use triomphe::Arc;

/// Magic header on every packed blob.
const MAGIC: &[u8; 4] = b"GXAS";

/// Maximum expression nesting depth accepted by [`Expr::decode`].
const MAX_EXPR_DECODE_DEPTH: u32 = 16_384;

thread_local! {
    static EXPR_DECODE_DEPTH: Cell<u32> = const { Cell::new(0) };
}

struct ExprDepthGuard(u32);

impl ExprDepthGuard {
    fn enter() -> Result<Self, PackError> {
        EXPR_DECODE_DEPTH.with(|d| {
            let cur = d.get();
            if cur >= MAX_EXPR_DECODE_DEPTH {
                return Err(PackError::InvalidFormat);
            }
            d.set(cur + 1);
            Ok(Self(cur))
        })
    }
}

impl Drop for ExprDepthGuard {
    fn drop(&mut self) {
        EXPR_DECODE_DEPTH.with(|d| d.set(self.0));
    }
}

/// Under an image session the id and origin travel with the
/// expression; the syntax codec mints a fresh id and takes the unit's
/// origin.
impl Expr {
    fn syntax_len(&self) -> usize {
        <i32 as Pack>::encoded_len(&self.pos.line)
            + <i32 as Pack>::encoded_len(&self.pos.column)
            + self.kind.encoded_len()
            + self.dec.encoded_len()
    }

    fn syntax_encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        <i32 as Pack>::encode(&self.pos.line, buf)?;
        <i32 as Pack>::encode(&self.pos.column, buf)?;
        self.kind.encode(buf)?;
        self.dec.encode(buf)
    }

    fn syntax_decode(
        buf: &mut impl Buf,
        id: ExprId,
        ori: Arc<Origin>,
    ) -> Result<Self, PackError> {
        let guard = ExprDepthGuard::enter()?;
        let decode = || {
            let line = <i32 as Pack>::decode(buf)?;
            let column = <i32 as Pack>::decode(buf)?;
            let kind = <ExprKind as Pack>::decode(buf)?;
            let dec = <Option<Arc<Decorations>> as Pack>::decode(buf)?;
            Ok(Expr {
                id,
                ori,
                pos: SourcePosition { line, column },
                kind,
                dec,
                str_form: Default::default(),
                radix: Default::default(),
                end: Default::default(),
            })
        };
        if guard.0 & 31 == 0 { crate::stack::ensure_sufficient(decode) } else { decode() }
    }
}

/// Under an image session an expression is an object carrying its id
/// and origin, written once and referenced afterwards (a node's spec
/// and a definition's body are clones of subtrees of one tree); the
/// syntax codec mints a fresh id and takes the unit's origin. The
/// process-static [`NOP`] is a flag alone and decodes to the reader's:
/// its id, minted at the process's first compile, would stretch the
/// image's id span back to it.
impl Pack for Expr {
    fn encoded_len(&self) -> usize {
        if image::is_encoding() {
            image::object_len(&image::expr_key(self), |k| (*k, ()), |e| &mut e.exprs)
        } else {
            self.syntax_len()
        }
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        if image::is_encoding() {
            image::object_encode(
                &image::expr_key(self),
                |k| (*k, ()),
                |e| &mut e.exprs,
                buf,
                |buf| {
                    let nop = self.id == NOP.id;
                    nop.encode(buf)?;
                    if nop {
                        return Ok(());
                    }
                    self.id.encode(buf)?;
                    image::origin_encode(&self.ori, buf)?;
                    self.syntax_encode(buf)
                },
            )
        } else {
            self.syntax_encode(buf)
        }
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        if image::is_decoding() {
            image::object_decode(
                buf,
                |buf| {
                    if bool::decode(buf)? {
                        return Ok((**NOP).clone());
                    }
                    let id = ExprId::decode(buf)?;
                    let ori = image::origin_decode(buf)?;
                    Self::syntax_decode(buf, id, ori)
                },
                |b| Self::decode(b),
            )
        } else {
            Self::syntax_decode(buf, ExprId::new(), get_origin())
        }
    }
}

/// An interface item packs its position as an expression does; its
/// origin travels under an image session, and the syntax codec takes the
/// unit's.
impl Pack for SigItem {
    fn encoded_len(&self) -> usize {
        let ori = match image::is_encoding() {
            false => 0,
            true => image::origin_len(&self.ori),
        };
        self.comments.encoded_len()
            + self.eol.encoded_len()
            + self.doc.encoded_len()
            + self.kind.encoded_len()
            + <i32 as Pack>::encoded_len(&self.pos.line)
            + <i32 as Pack>::encoded_len(&self.pos.column)
            + ori
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        self.comments.encode(buf)?;
        self.eol.encode(buf)?;
        self.doc.encode(buf)?;
        self.kind.encode(buf)?;
        <i32 as Pack>::encode(&self.pos.line, buf)?;
        <i32 as Pack>::encode(&self.pos.column, buf)?;
        if image::is_encoding() {
            image::origin_encode(&self.ori, buf)?
        }
        Ok(())
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let comments = Pack::decode(buf)?;
        let eol = Pack::decode(buf)?;
        let doc = Pack::decode(buf)?;
        let kind = Pack::decode(buf)?;
        let line = <i32 as Pack>::decode(buf)?;
        let column = <i32 as Pack>::decode(buf)?;
        let ori = match image::is_decoding() {
            false => get_origin(),
            true => image::origin_decode(buf)?,
        };
        Ok(SigItem {
            comments,
            eol,
            doc,
            kind,
            pos: SourcePosition { line, column },
            ori,
        })
    }
}

fn codec_error(e: PackError) -> anyhow::Error {
    anyhow::anyhow!("packed AST codec error: {e:?}")
}

/// The graphix-types version that writes and reads blobs.
const VERSION: &str = env!("CARGO_PKG_VERSION");

const fn fnv1a(mut h: u64, s: &str) -> u64 {
    let b = s.as_bytes();
    let mut i = 0;
    while i < b.len() {
        h ^= b[i] as u64;
        h = h.wrapping_mul(0x100000001b3);
        i += 1;
    }
    h
}

/// The sources of every type a blob holds: derived `Pack` writes variant
/// indices, so two builds read each other's blobs only from the same
/// definitions, whatever their version strings say. Its evaluation steps
/// grow with the sources' length, past the lint's fixed count.
#[allow(long_running_const_eval)]
const LAYOUT: u64 = {
    let mut h = 0xcbf29ce484222325;
    h = fnv1a(h, include_str!("mod.rs"));
    h = fnv1a(h, include_str!("binop.rs"));
    h = fnv1a(h, include_str!("modpath.rs"));
    h = fnv1a(h, include_str!("pattern.rs"));
    h = fnv1a(h, include_str!("serialize.rs"));
    h = fnv1a(h, include_str!("../typ/mod.rs"));
    h = fnv1a(h, include_str!("../typ/fntyp.rs"));
    fnv1a(h, include_str!("../typ/tvar/mod.rs"))
};

fn put_header(buf: &mut BytesMut) {
    buf.put_slice(MAGIC);
    pack::encode_varint(VERSION.len() as u64, buf);
    buf.put_slice(VERSION.as_bytes());
    buf.put_u64(LAYOUT);
}

fn check_magic(bytes: &mut &[u8]) -> Result<()> {
    if bytes.len() < MAGIC.len() || &bytes[..MAGIC.len()] != MAGIC {
        bail!("packed AST: bad magic header");
    }
    bytes.advance(MAGIC.len());
    let n = pack::decode_varint(bytes).map_err(codec_error)? as usize;
    if bytes.len() < n {
        bail!("packed AST: truncated header");
    }
    let theirs = String::from_utf8_lossy(&bytes[..n]).into_owned();
    bytes.advance(n);
    if theirs != VERSION {
        bail!(
            "packed AST written by graphix-types {theirs}, read by {VERSION}: rebuild \
             the package with this compiler"
        )
    }
    if bytes.len() < 8 || bytes.get_u64() != LAYOUT {
        bail!(
            "packed AST written by another build of graphix-types {VERSION}: rebuild \
             the package with this compiler"
        )
    }
    Ok(())
}

/// Serialize a module's top-level expressions to a packed blob.
pub fn pack_module(exprs: &[Expr]) -> Result<Bytes> {
    let mut buf = BytesMut::new();
    put_header(&mut buf);
    pack::encode_varint(exprs.len() as u64, &mut buf);
    for e in exprs {
        e.encode(&mut buf).map_err(codec_error)?;
    }
    Ok(buf.freeze())
}

/// Deserialize a module's top-level expressions from a packed blob, setting
/// every node's `ori` to `ori` and minting fresh ids. `bytes` must come from
/// [`pack_module`] in the same compiler build.
pub fn unpack_module(mut bytes: &[u8], ori: Arc<Origin>) -> Result<Arc<[Expr]>> {
    let _profile = profile::phase(Phase::Decode);
    check_magic(&mut bytes)?;
    let _unit = OriginScope::enter(ori);
    let n = pack::decode_varint(&mut bytes).map_err(codec_error)? as usize;
    let mut v: LPooled<Vec<Expr>> = LPooled::take();
    for _ in 0..n {
        v.push(Expr::decode(&mut bytes).map_err(codec_error)?);
    }
    Ok(Arc::from_iter(v.drain(..)))
}

/// Serialize a module interface (`.gxi`) signature to a packed blob.
pub fn pack_sig(sig: &Sig) -> Result<Bytes> {
    let mut buf = BytesMut::new();
    put_header(&mut buf);
    sig.encode(&mut buf).map_err(codec_error)?;
    Ok(buf.freeze())
}

/// Deserialize a module interface signature from a packed blob.
pub fn unpack_sig(mut bytes: &[u8], ori: Arc<Origin>) -> Result<Sig> {
    let _profile = profile::phase(Phase::Decode);
    check_magic(&mut bytes)?;
    let _unit = OriginScope::enter(ori);
    Sig::decode(&mut bytes).map_err(codec_error)
}

/// Serialize a whole package's modules as one blob: a list of
/// `(vfs_path_key, source, packed_module_ast)`, each `ast` a
/// `pack_module`/`pack_sig` blob decoded lazily at module resolution.
pub fn pack_index(entries: &[(ArcStr, ArcStr, Bytes)]) -> Result<Bytes> {
    let mut buf = BytesMut::new();
    put_header(&mut buf);
    pack::encode_varint(entries.len() as u64, &mut buf);
    for (path, source, ast) in entries {
        path.encode(&mut buf).map_err(codec_error)?;
        source.encode(&mut buf).map_err(codec_error)?;
        pack::encode_varint(ast.len() as u64, &mut buf);
        buf.put_slice(ast);
    }
    Ok(buf.freeze())
}

/// Decode a package index blob (see [`pack_index`]) into `(Path, VfsEntry)`
/// pairs; each entry's AST stays packed in `VfsEntry.packed`.
/// The blob is a compiled-in static, so each AST is a view into it.
pub fn unpack_index(mut bytes: &'static [u8]) -> Result<Vec<(Path, VfsEntry)>> {
    check_magic(&mut bytes)?;
    let n = pack::decode_varint(&mut bytes).map_err(codec_error)? as usize;
    let mut result = Vec::with_capacity(n);
    for _ in 0..n {
        let path = ArcStr::decode(&mut bytes).map_err(codec_error)?;
        let source = ArcStr::decode(&mut bytes).map_err(codec_error)?;
        let ast_len = pack::decode_varint(&mut bytes).map_err(codec_error)? as usize;
        if bytes.len() < ast_len {
            bail!("packed index: truncated module AST");
        }
        let ast = Bytes::from_static(&bytes[..ast_len]);
        bytes.advance(ast_len);
        result.push((Path::from(path), VfsEntry { source, packed: Some(ast) }));
    }
    Ok(result)
}

#[cfg(test)]
#[path = "serialize_test.rs"]
mod test;
