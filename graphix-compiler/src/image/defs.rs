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
        Around, BodyShare, BodyShared, DefBody, DefOrigin, Held, LambdaDef,
        tables_decode, tables_encode,
    },
    typ::FnType,
};
use bytes::{Buf, BufMut};
use netidx_core::pack::{Pack, PackError, encode_varint};
use parking_lot::Mutex;
use std::sync::Arc as SArc;
use triomphe::Arc;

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

/// What a definition's compiles share: its lowerings and its
/// prototype call's id (whose ids its check table has rows for), the
/// check's specs, its lambda literals' shares, any held returned-function
/// captures, and whether it is nested in an enclosing definition. Written
/// as a shared image object keyed by `Arc` address so every definition and
/// enclosing `literals` entry naming one share decodes to the same one.
/// The kernels its run-time binds built are a cache, built again after a
/// restore.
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
                specs,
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
            encode_varint(specs.len() as u64, buf);
            for (id, e) in specs.iter() {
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

fn body_share_decode(buf: &mut impl Buf) -> Result<BodyShare, PackError> {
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
                shared.specs.insert(id, Pack::decode(sub)?);
            }
            for _ in 0..image::count_decode(sub)? {
                let id = ExprId::decode(sub)?;
                let share = crate::stack::ensure_sufficient(|| body_share_decode(sub))?;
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
}

pub(crate) fn def_encode(
    def: &LambdaDef,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    let LambdaDef {
        id,
        arena: _,
        env,
        scope,
        argspec,
        typ,
        table,
        shared,
        facts,
        param_calls,
        recursion,
        no_loop: _,
        source,
        origin,
        level,
        captures: _,
    } = def;
    // a runtime-built definition exists only once a cycle ran
    let DefOrigin::Source { body, flags, spec, enclosing, body_lexical: _ } = origin
    else {
        return Err(PackError::Application(super::NOT_QUIESCENT));
    };
    id.encode(buf)?;
    lexical_encode(env, buf)?;
    scope_encode(scope, buf)?;
    argspec.encode(buf)?;
    typ.encode(buf)?;
    facts.lock().encode(buf)?;
    param_calls.lock().encode(buf)?;
    recursion.lock().encode(buf)?;
    source.encode(buf)?;
    level.encode(buf)?;
    body_encode(body, buf)?;
    flags_encode(*flags, buf)?;
    spec.as_ref().encode(buf)?;
    enclosing.declared.encode(buf)?;
    enclosing.instances.encode(buf)?;
    tables_encode(table.get(), buf)?;
    body_share_encode(shared, buf)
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
    let typ: Arc<FnType> = Pack::decode(buf)?;
    let facts = LambdaFacts::decode(buf)?;
    let param_calls = super::super::node::lambda::ParamCalls::decode(buf)?;
    let recursion = Pack::decode(buf)?;
    let source = Pack::decode(buf)?;
    let level = Pack::decode(buf)?;
    let body = body_decode(buf)?;
    let flags = flags_decode(buf)?;
    let spec: Expr = Pack::decode(buf)?;
    let enclosing =
        Around { declared: Pack::decode(buf)?, instances: Pack::decode(buf)? };
    let table = std::sync::Arc::new(tables_decode(buf)?);
    let shared = body_share_decode(buf)?;
    ctx.wrap_lambda(LambdaDef::of_source(
        id,
        env,
        scope,
        argspec,
        typ,
        table,
        shared,
        facts,
        param_calls,
        recursion,
        source,
        level,
        body,
        flags,
        Arc::new(spec),
        enclosing,
    ));
    Ok(id)
}
