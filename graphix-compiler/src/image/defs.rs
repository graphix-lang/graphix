//! A lambda definition under an image is data: the source body, the
//! environment snapshot, the scope, the checked scheme and the
//! analysis facts. The `init` closure is rebuilt from that data by the
//! same function `Lambda::compile` uses, and a builtin's retained check
//! `Apply` is rebuilt on first use.

use super::{
    Compiled, flags_decode, flags_encode, lexical_decode, lexical_encode, scope_decode,
    scope_encode,
};
use crate::{
    ExecCtx, LambdaId,
    effects::LambdaFacts,
    env::Bind,
    expr::{Arg, Expr, ExprId},
    image,
    node::lambda::{
        Around, BodyShare, BodyShared, DefBody, DefKind, DefOrigin, DefShare, DefSource,
        DefTable, Held, LambdaDef, SourceData, tables_decode, tables_encode,
    },
    typ::FnType,
};
use bytes::{Buf, BufMut};
use netidx_core::pack::{Pack, PackError, encode_varint};
use parking_lot::Mutex;
use std::sync::Arc as SArc;
use triomphe::Arc;

fn kind_encode(kind: &DefKind, buf: &mut impl BufMut) -> Result<(), PackError> {
    match kind {
        DefKind::Expr => {
            buf.put_u8(0);
            Ok(())
        }
        DefKind::BuiltIn(name) => {
            buf.put_u8(1);
            name.encode(buf)
        }
        DefKind::Collection(intrinsic) => {
            buf.put_u8(2);
            intrinsic.encode(buf)
        }
    }
}

fn kind_decode(buf: &mut impl Buf) -> Result<DefKind, PackError> {
    if !buf.has_remaining() {
        return Err(PackError::BufferShort);
    }
    match buf.get_u8() {
        0 => Ok(DefKind::Expr),
        1 => Ok(DefKind::BuiltIn(Pack::decode(buf)?)),
        2 => Ok(DefKind::Collection(Pack::decode(buf)?)),
        _ => Err(PackError::UnknownTag),
    }
}

fn body_encode(body: &DefBody, buf: &mut impl BufMut) -> Result<(), PackError> {
    match body {
        DefBody::Expr(e) => {
            buf.put_u8(0);
            e.as_ref().encode(buf)
        }
        DefBody::BuiltIn(name) => {
            buf.put_u8(1);
            name.encode(buf)
        }
        DefBody::Collection(intrinsic) => {
            buf.put_u8(2);
            intrinsic.encode(buf)
        }
    }
}

fn body_decode(buf: &mut impl Buf) -> Result<DefBody, PackError> {
    if !buf.has_remaining() {
        return Err(PackError::BufferShort);
    }
    match buf.get_u8() {
        0 => Ok(DefBody::Expr(Arc::new(Pack::decode(buf)?))),
        1 => Ok(DefBody::BuiltIn(Pack::decode(buf)?)),
        2 => Ok(DefBody::Collection(Pack::decode(buf)?)),
        _ => Err(PackError::UnknownTag),
    }
}

fn source_data_encode(
    data: &SArc<SourceData>,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    let key = SArc::as_ptr(data) as usize;
    image::object_encode(
        &key,
        |k| (*k, data.clone()),
        |e| &mut e.ext::<Compiled>().def_sources,
        buf,
        |buf| {
            body_encode(&data.body, buf)?;
            data.spec.as_ref().encode(buf)?;
            data.enclosing.declared.encode(buf)?;
            data.enclosing.instances.encode(buf)
        },
    )
}

pub(crate) fn source_data_decode(
    buf: &mut impl Buf,
) -> Result<SArc<SourceData>, PackError> {
    image::foreign_decode(
        buf,
        |sub| {
            let body = body_decode(sub)?;
            let spec: Expr = Pack::decode(sub)?;
            let enclosing =
                Around { declared: Pack::decode(sub)?, instances: Pack::decode(sub)? };
            Ok(SArc::new(SourceData { body, spec: Arc::new(spec), enclosing }))
        },
        |b| source_data_decode(b),
    )
}

fn source_decode(buf: &mut impl Buf) -> Result<DefSource, PackError> {
    let ord = image::object_ref(buf)?;
    let decoder = image::decoding(|d| d.shared()).ok_or(PackError::InvalidFormat)?;
    Ok(DefSource::imaged(decoder, ord))
}

/// What a definition's compiles share: its lowerings and its
/// prototype call's id (whose ids its check table has rows for), its
/// lambda literals' shares, any held returned-function captures, and
/// whether it is nested in an enclosing definition. Written as a shared
/// image object keyed by `Arc` address so every definition and
/// enclosing `literals` entry naming one share decodes to the same one.
/// `specs` and `bound` are caches rebuilt on demand after a restore.
fn body_share_encode(share: &BodyShare, buf: &mut impl BufMut) -> Result<(), PackError> {
    let key = SArc::as_ptr(share) as usize;
    image::object_encode(
        &key,
        |k| (*k, share.clone()),
        |e| &mut e.ext::<Compiled>().body_shares,
        buf,
        |buf| {
            let shared = share.lock();
            let BodyShared {
                lowerings,
                specs: _,
                specs_seeded: _,
                literals,
                prototype,
                bound: _,
                held,
                nested,
            } = &*shared;
            encode_varint(lowerings.len() as u64, buf);
            for (id, e) in lowerings.iter() {
                id.encode(buf)?;
                e.encode(buf)?;
            }
            encode_varint(literals.len() as u64, buf);
            for (id, child) in literals.iter() {
                id.encode(buf)?;
                crate::stack::ensure_sufficient(|| body_share_encode(child, buf))?;
            }
            prototype.encode(buf)?;
            held.is_some().encode(buf)?;
            if let Some(Held { id, binds }) = held {
                id.encode(buf)?;
                encode_varint(binds.len() as u64, buf);
                for b in binds {
                    b.as_ref().encode(buf)?;
                }
            }
            nested.encode(buf)
        },
    )
}

pub(crate) fn body_share_decode(buf: &mut impl Buf) -> Result<BodyShare, PackError> {
    graphix_types::image::with_decode_depth(|| {
        crate::stack::ensure_sufficient(|| {
            image::foreign_decode(
                buf,
                |sub| {
                    let mut shared = BodyShared::default();
                    for _ in 0..image::count_decode(sub)? {
                        let id = ExprId::decode(sub)?;
                        shared.lowerings.insert(id, Expr::decode(sub)?);
                    }
                    for _ in 0..image::count_decode(sub)? {
                        let id = ExprId::decode(sub)?;
                        let share = body_share_decode(sub)?;
                        shared.literals.insert(id, share);
                    }
                    shared.prototype = Pack::decode(sub)?;
                    if bool::decode(sub)? {
                        let id = LambdaId::decode(sub)?;
                        let n = image::count_decode(sub)?;
                        let mut binds = Vec::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            binds.push(Arc::new(Bind::decode(sub)?));
                        }
                        shared.held = Some(Held { id, binds });
                    }
                    shared.nested = bool::decode(sub)?;
                    Ok(BodyShare::new(Mutex::new(shared)))
                },
                |b| body_share_decode(b),
            )
        })
    })
}

fn share_decode(buf: &mut impl Buf) -> Result<DefShare, PackError> {
    let ord = image::object_ref(buf)?;
    let decoder = image::decoding(|d| d.shared()).ok_or(PackError::InvalidFormat)?;
    Ok(DefShare::imaged(decoder, ord))
}

pub(crate) fn def_encode(
    def: &LambdaDef,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    let LambdaDef {
        id,
        env,
        scope,
        argspec,
        sealed_typ: _,
        zonked_typ: _,
        table,
        shared,
        known_facts,
        facts,
        param_calls,
        recursion,
        no_loop: _,
        source,
        origin,
        level,
        bind_id,
        trait_method,
        captures: _,
        ..
    } = def;
    let (typ, imaged_table) = match table.get() {
        Some(t) => {
            let (sig, tbl) = DefTable::imaged_with_sig(def.sig(), t);
            (sig, Some((t, tbl)))
        }
        None => (def.sig().clone(), None),
    };
    // a runtime-built definition exists only once a cycle ran
    let DefOrigin::Source { kind, flags, data, body_lexical: _ } = origin else {
        return Err(PackError::Application(super::NOT_QUIESCENT));
    };
    let data = data.get_arc().ok_or(PackError::InvalidFormat)?;
    id.encode(buf)?;
    lexical_encode(env, buf)?;
    scope_encode(scope, buf)?;
    argspec.encode(buf)?;
    typ.encode(buf)?;
    known_facts.lock().encode(buf)?;
    facts.lock().encode(buf)?;
    param_calls.lock().encode(buf)?;
    recursion.lock().encode(buf)?;
    source.encode(buf)?;
    level.encode(buf)?;
    kind_encode(kind, buf)?;
    flags_encode(*flags, buf)?;
    source_data_encode(data, buf)?;
    bind_id.get().copied().encode(buf)?;
    trait_method.get().cloned().encode(buf)?;
    tables_encode(imaged_table.as_ref().map(|(t, i)| (*t, i)), buf)?;
    body_share_encode(shared.get(), buf)
}

/// Rebuild a definition and register it in `ctx.lambda_defs`.
pub(crate) fn def_decode(
    ctx: &mut ExecCtx<'_>,
    buf: &mut impl Buf,
) -> Result<LambdaId, PackError> {
    let id = LambdaId::decode(buf)?;
    let env = lexical_decode(buf)?;
    let scope = scope_decode(buf)?;
    let argspec: Arc<[Arg]> = Pack::decode(buf)?;
    let typ: crate::TypArc<FnType> = Pack::decode(buf)?;
    let known_facts = LambdaFacts::decode(buf)?;
    let facts = LambdaFacts::decode(buf)?;
    let param_calls = super::super::node::lambda::ParamCalls::decode(buf)?;
    let recursion = Pack::decode(buf)?;
    let source = Pack::decode(buf)?;
    let level = Pack::decode(buf)?;
    let kind = kind_decode(buf)?;
    let flags = flags_decode(buf)?;
    let data = source_decode(buf)?;
    let bind_id = Pack::decode(buf)?;
    let trait_method = Pack::decode(buf)?;
    let table = std::sync::Arc::new(tables_decode(buf)?);
    let shared = share_decode(buf)?;
    ctx.wrap_lambda(LambdaDef::from_image(
        id,
        env,
        scope,
        argspec,
        typ,
        table,
        shared,
        known_facts,
        facts,
        param_calls,
        recursion,
        source,
        level,
        kind,
        flags,
        data,
        bind_id,
        trait_method,
    ));
    Ok(id)
}
