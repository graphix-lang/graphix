//! The registration image: a compiler session's state after the
//! package root modules compiled and before any cycle ran, so a warm
//! start restores it instead of compiling. Layout: magic, version, the
//! ISA description, the build fingerprint, the heap, trailer and id-count
//! offsets, then the
//! environment, the definitions, the context's tables, the root nodes,
//! the root scope and the program root, all under one image session,
//! then the instance heap, the shared objects' definitions, the trailer
//! (the instance table, the eager object counts and every definition's
//! offset) and last the id counts, known once the session ends. The
//! writer encodes in one pass; the reader takes the counts before
//! anything decodes.

use super::{
    Compiled, DecodeImage, EncodeImage, IdCounts, ImageBuf, ImageDecoder, ImageEncoder,
    Restored, SharedDecoder, defs, nodes, scope_decode, scope_encode,
};
use crate::{
    BindId, BuiltinBindInfo, CompileCtx, DefAssertion, ExecCtx, ExecState, LambdaId,
    LambdaInstanceId, Node, Saved, Scope,
    analysis::BindReads,
    env::Env,
    expr::ExprId,
    image,
    node::{callsite::InstanceRefs, lambda::LambdaDef},
    profile::{self, Phase},
    typ::Type,
};
use ahash::AHashMap;
use arcstr::ArcStr;
use bytes::{Buf, BufMut, Bytes};
use log::{info, warn};
use netidx_core::pack::{Pack, PackError, decode_varint, encode_varint};

const MAGIC: &[u8; 4] = b"GXIM";

/// The registration image's format; a cache key includes it.
pub const REGISTRATION_FORMAT: u8 = 121;

/// `PackError::Application` payload: the session holds state the
/// image cannot carry (a pending settle, an open gate or resolving
/// lambda, core hook sites, or state a cycle created: a raised handler,
/// a kernel or call site that ran, a runtime-built definition).
pub const NOT_QUIESCENT: u64 = 2;

/// `PackError::Application` payload: reserving or committing the JIT
/// arena to install the image's restored kernels ran out of memory.
pub const JIT_ARENA_OOM: u64 = 3;

/// The program a session compiled after its packages, when it did: the
/// runtime hands its embedder the root's id, output flag and type, and
/// prints at a restore the warnings its compile printed.
#[derive(Debug, Clone)]
pub struct ProgramRoot {
    pub id: ExprId,
    pub output: bool,
    pub typ: Type,
    pub warnings: Vec<ArcStr>,
}

impl Pack for ProgramRoot {
    fn encoded_len(&self) -> usize {
        self.id.encoded_len()
            + self.output.encoded_len()
            + self.typ.encoded_len()
            + self.warnings.encoded_len()
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        self.id.encode(buf)?;
        self.output.encode(buf)?;
        self.typ.encode(buf)?;
        self.warnings.encode(buf)
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        Ok(ProgramRoot {
            id: Pack::decode(buf)?,
            output: Pack::decode(buf)?,
            typ: Pack::decode(buf)?,
            warnings: Pack::decode(buf)?,
        })
    }
}

/// The root nodes and scope a restored registration hands back to the
/// runtime, which owns them exactly as it owns compiled ones.
pub struct Registration {
    pub nodes: Vec<(ExprId, Node)>,
    pub scope: Scope,
    pub program: Option<ProgramRoot>,
}

/// The context's tables that registration fills and later compiles
/// read; each is a plain list on the wire.
struct Tables<'a> {
    defs: Vec<&'a LambdaDef>,
    bind_to_lambda: Vec<(BindId, LambdaId)>,
    builtin_bindings: Vec<(BindId, BuiltinBindInfo)>,
    fn_forward_resolutions: Vec<(BindId, LambdaId)>,
    connect_targets: Vec<BindId>,
    batch_connect_targets: Vec<BindId>,
    bind_reads: Vec<(BindId, BindReads)>,
    tags: Vec<ArcStr>,
    /// The definition assertions a later compile or run-time bind still
    /// checks.
    def_assertions: Vec<DefAssertion>,
}

impl<'a> Tables<'a> {
    fn collect(ctx: &'a CompileCtx) -> Result<Self, PackError> {
        let mut defs: Vec<&LambdaDef> = ctx
            .lambda_defs
            .iter()
            .map(|(_, v)| v.downcast_ref::<LambdaDef>().ok_or(PackError::InvalidFormat))
            .collect::<Result<_, _>>()?;
        defs.sort_by_key(|d| d.id);
        let mut bind_to_lambda: Vec<(BindId, LambdaId)> = ctx
            .bind_to_lambda
            .iter()
            .map(|(b, v)| {
                let d = v.downcast_ref::<LambdaDef>().ok_or(PackError::InvalidFormat)?;
                Ok((*b, d.id))
            })
            .collect::<Result<_, PackError>>()?;
        bind_to_lambda.sort();
        let mut builtin_bindings: Vec<_> =
            ctx.builtin_bindings.iter().map(|(b, i)| (*b, i.clone())).collect();
        builtin_bindings.sort_by_key(|(b, _)| *b);
        let mut fn_forward_resolutions: Vec<_> =
            ctx.fn_forward_resolutions.iter().map(|(b, l)| (*b, *l)).collect();
        fn_forward_resolutions.sort();
        let mut connect_targets: Vec<_> = ctx.connect_targets.iter().copied().collect();
        connect_targets.sort();
        let mut batch_connect_targets: Vec<_> =
            ctx.batch_connect_targets.iter().copied().collect();
        batch_connect_targets.sort();
        let mut bind_reads: Vec<_> =
            ctx.bind_reads.lock().iter().map(|(b, r)| (*b, r.clone())).collect();
        bind_reads.sort_by_key(|(b, _)| *b);
        let mut tags: Vec<_> = ctx.tags.iter().cloned().collect();
        tags.sort();
        let def_assertions = ctx.def_assertions.lock().clone();
        Ok(Tables {
            defs,
            bind_to_lambda,
            builtin_bindings,
            fn_forward_resolutions,
            connect_targets,
            batch_connect_targets,
            bind_reads,
            tags,
            def_assertions,
        })
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        encode_varint(self.defs.len() as u64, buf);
        for d in &self.defs {
            defs::def_encode(d, buf)?;
        }
        self.bind_to_lambda.encode(buf)?;
        self.builtin_bindings.encode(buf)?;
        self.fn_forward_resolutions.encode(buf)?;
        self.connect_targets.encode(buf)?;
        self.batch_connect_targets.encode(buf)?;
        self.bind_reads.encode(buf)?;
        self.tags.encode(buf)?;
        self.def_assertions.encode(buf)
    }
}

fn restore_tables(ctx: &mut ExecCtx<'_>, buf: &mut impl Buf) -> Result<(), PackError> {
    let n = image::decode_count(buf, 1)?;
    for _ in 0..n {
        defs::def_decode(ctx, buf)?;
    }
    let bind_to_lambda: Vec<(BindId, LambdaId)> = Pack::decode(buf)?;
    for (b, l) in bind_to_lambda {
        let v = ctx.lambda_defs.get(&l).ok_or(PackError::InvalidFormat)?.clone();
        ctx.bind_to_lambda.insert(b, v);
    }
    let builtin_bindings: Vec<(BindId, BuiltinBindInfo)> = Pack::decode(buf)?;
    for (b, i) in builtin_bindings {
        ctx.builtin_bindings.insert(b, i);
    }
    ctx.fn_forward_resolutions.extend(<Vec<(BindId, LambdaId)> as Pack>::decode(buf)?);
    ctx.connect_targets.extend(<Vec<BindId> as Pack>::decode(buf)?);
    ctx.batch_connect_targets.extend(<Vec<BindId> as Pack>::decode(buf)?);
    ctx.bind_reads.lock().extend(<Vec<(BindId, BindReads)> as Pack>::decode(buf)?);
    ctx.tags.extend(<Vec<ArcStr> as Pack>::decode(buf)?);
    ctx.def_assertions.lock().extend(<Vec<DefAssertion> as Pack>::decode(buf)?);
    Ok(())
}

impl ExecState {
    /// The registration image of this session with `nodes` as the root
    /// nodes, or an error naming what the image cannot carry.
    pub fn write_registration(
        &self,
        nodes: &[(ExprId, &Node)],
        scope: &Scope,
        program: Option<&ProgramRoot>,
    ) -> Result<Bytes, PackError> {
        let busy = [
            ("an open definition gate", self.def_gate_depth != 0),
            ("lambdas resolving", !self.resolving_lambdas.lock().is_empty()),
            ("core hook sites", !self.core_hook_sites.lock().is_empty()),
        ];
        if let Some((what, _)) = busy.iter().find(|(_, b)| *b) {
            warn!("the session is not quiescent: {what}");
            return Err(PackError::Application(NOT_QUIESCENT));
        }
        let tables = Tables::collect(self)?;
        let mut enc = ImageEncoder::new();
        enc.ext::<Compiled>().defer_instances = program.is_some();
        let isa = crate::fusion::emit::isa_description();
        let mut buf = ImageBuf::default();
        buf.put_slice(MAGIC);
        buf.put_u8(REGISTRATION_FORMAT);
        let seal_at = buf.len();
        buf.put_u32(0);
        isa.encode(&mut buf)?;
        crate::fusion::emit::build_fingerprint().encode(&mut buf)?;
        let offsets_at = buf.len();
        buf.put_u64(0);
        buf.put_u64(0);
        buf.put_u64(0);
        let body_at = buf.len();
        EncodeImage::with(&mut enc, || -> Result<(), PackError> {
            let p = profile::phase(Phase::ImageEncode);
            self.env.encode(&mut buf)?;
            let env_bytes = buf.len() - body_at;
            tables.encode(&mut buf)?;
            let defs_bytes = buf.len() - body_at - env_bytes;
            encode_varint(nodes.len() as u64, &mut buf);
            for (id, n) in nodes {
                id.encode(&mut buf)?;
                n.image_encode(&mut buf)?;
            }
            let nodes_bytes = buf.len() - body_at - env_bytes - defs_bytes;
            scope_encode(scope, &mut buf)?;
            program.is_some().encode(&mut buf)?;
            if let Some(p) = program {
                p.encode(&mut buf)?;
            }
            let heap_at = buf.len();
            drop(p);
            let p = profile::phase(Phase::ImageHeap);
            loop {
                let Some((id, body)) =
                    image::encoding(|e| e.ext::<Compiled>().deferred.pop()).flatten()
                else {
                    break;
                };
                let at = buf.len() as u64;
                body(&mut buf)?;
                image::encoding(|e| e.ext::<Compiled>().instances.insert(id, at));
            }
            let defs_at = buf.len();
            let offsets = image::encoding(|e| e.finish(&mut buf))
                .ok_or(PackError::InvalidFormat)?;
            let table_at = buf.len();
            drop(p);
            let _p = profile::phase(Phase::ImageTrailer);
            let instances =
                image::encoding(|e| std::mem::take(&mut e.ext::<Compiled>().instances))
                    .unwrap_or_default();
            let mut refs = image::encoding(|e| {
                std::mem::take(&mut e.ext::<Compiled>().instance_refs)
            })
            .unwrap_or_default();
            encode_varint(instances.len() as u64, &mut buf);
            for (id, at) in instances {
                id.encode(&mut buf)?;
                encode_varint(at, &mut buf);
                let r =
                    refs.remove(&id).ok_or(PackError::Application(image::NOT_IMAGED))?;
                encode_varint(r.encoded_len() as u64, &mut buf);
                r.encode(&mut buf)?;
            }
            encode_varint(offsets.len() as u64, &mut buf);
            for (at, len) in offsets {
                encode_varint(at, &mut buf);
                encode_varint(len, &mut buf);
            }
            buf.patch_u64(offsets_at, heap_at as u64);
            buf.patch_u64(offsets_at + 8, table_at as u64);
            info!(
                "registration image: env {env_bytes} defs {defs_bytes} nodes {nodes_bytes} \
                 heap {} objects {} total {} bytes",
                defs_at - heap_at,
                table_at - defs_at,
                buf.len()
            );
            Ok(())
        })?;
        let counts_at = buf.len();
        enc.counts().encode(&mut buf)?;
        buf.patch_u64(offsets_at + 16, counts_at as u64);
        buf.seal(seal_at);
        Ok(buf.freeze())
    }
}

impl ExecCtx<'_> {
    // XCR gemini for gemini: [bug/medium] Failed `ExecCtx::read_registration` rollback
    // leaves leaked `DefAssertion`s and `StaticCallees` joins in `CompileCtx` when
    // `GX::new` falls back to cold compile (`Saved` ignores both `def_assertions` and
    // `static_callees`): `restore_tables` appends decoded assertions into
    // `ctx.def_assertions` (re-serialized into later images by `Tables::collect`), and
    // `Module::image_decode` eagerly calls `p.join(ctx)` (`static_callees.join`) before
    // later sibling decoding finishes, dropping `Module` without `delete`/`unjoin` on
    // error and leaking stale entries into `static_callees` / `VarAliases`. Snapshot
    // and truncate `ctx.def_assertions` on rollback, and defer `p.join(ctx)` until
    // `apply_deferred()` (or save/restore `static_callees` joins in `Saved`). (ti-37)
    // 2026-12-10 gemini: Snapshotted and truncated CompileCtx::def_assertions in
    // Saved::take_with/restore, deferred Module::image_decode interface joins via
    // CompileCtx::pending_joins until ExecCtx::apply_deferred (cleared on
    // drop_deferred), bounded registration body slice to body_at..heap_at, and used
    // decode_count/PREALLOC_CAP in registration table/node decoding; regression tests:
    // image::registration::tests::failed_read_registration_rolls_back_def_assertions_and_static_callees_joins
    // and
    // lang::image::corrupt_registration_and_fused_program_images_never_panic_oom_or_poison_ids
    /// Restore a registration image into this session, which must have
    /// its builtins registered and nothing compiled. The decoder stays
    /// with the session for anything decoded later. A bad image fails
    /// the read and leaves the session as it was, so it can compile
    /// cold.
    pub fn read_registration(&mut self, image: Bytes) -> Result<Registration, PackError> {
        if self.image_decoder.get().is_some() {
            return Err(PackError::Application(NOT_QUIESCENT));
        }
        let saved = Saved::take(self);
        let mark = self.fusion.restored_mark();
        let mut nodes = Vec::new();
        match self.decode_registration(image, &mut nodes) {
            Ok((dec, scope, program)) => {
                let fresh = self.image_decoder.set(dec).is_ok();
                debug_assert!(fresh, "a session restores one registration image");
                self.apply_deferred();
                Ok(Registration { nodes, scope, program })
            }
            Err(e) => {
                saved.rollback(self, |ctx| {
                    for (_, mut n) in nodes {
                        n.delete(ctx);
                    }
                    ctx.drop_deferred();
                    ctx.fusion.forget_restored_since(mark);
                });
                Err(e)
            }
        }
    }

    fn decode_registration(
        &mut self,
        image: Bytes,
        nodes: &mut Vec<(ExprId, Node)>,
    ) -> Result<(SharedDecoder, Scope, Option<ProgramRoot>), PackError> {
        let mut bytes: &[u8] = &image;
        if bytes.len() < MAGIC.len() + 1 || &bytes[..MAGIC.len()] != MAGIC {
            return Err(PackError::InvalidFormat);
        }
        bytes.advance(MAGIC.len());
        if bytes.get_u8() != REGISTRATION_FORMAT {
            return Err(PackError::InvalidFormat);
        }
        if !image::sealed(&image, MAGIC.len() + 1) {
            warn!("the image is corrupt: its checksum does not match");
            return Err(PackError::InvalidFormat);
        }
        bytes.advance(4);
        let isa = String::decode(&mut bytes)?;
        if isa != crate::fusion::emit::isa_description() {
            warn!("the image was written for another isa: {isa}");
            return Err(PackError::InvalidFormat);
        }
        if u64::decode(&mut bytes)? != crate::fusion::emit::build_fingerprint() {
            warn!("the image was written by another build");
            return Err(PackError::InvalidFormat);
        }
        if bytes.remaining() < 24 {
            return Err(PackError::BufferShort);
        }
        let heap_at =
            usize::try_from(bytes.get_u64()).map_err(|_| PackError::InvalidFormat)?;
        let table_at =
            usize::try_from(bytes.get_u64()).map_err(|_| PackError::InvalidFormat)?;
        let counts_at =
            usize::try_from(bytes.get_u64()).map_err(|_| PackError::InvalidFormat)?;
        let body_at = image.len() - bytes.remaining();
        if heap_at < body_at
            || heap_at > table_at
            || table_at > counts_at
            || counts_at > image.len()
        {
            return Err(PackError::InvalidFormat);
        }
        let mut bytes = &image[body_at..heap_at];
        let mut counts_bytes = &image[counts_at..];
        let counts = IdCounts::decode(&mut counts_bytes)?;
        if counts_bytes.has_remaining() {
            return Err(PackError::InvalidFormat);
        }
        // the instance table's ids relocate inside the session; its
        // offsets, after it, are plain varints the decoder is made with
        let mut table = &image[table_at..counts_at];
        let n_instances = image::decode_count(&mut table, 3)?;
        let instances_at = table;
        for _ in 0..n_instances {
            decode_varint(&mut table)?;
            decode_varint(&mut table)?;
            let len = usize::try_from(decode_varint(&mut table)?)
                .map_err(|_| PackError::BufferShort)?;
            if len > table.remaining() {
                return Err(PackError::BufferShort);
            }
            table.advance(len);
        }
        let n = image::decode_count(&mut table, 2)?;
        let mut offsets = Vec::with_capacity(n.min(image::PREALLOC_CAP));
        for _ in 0..n {
            offsets.push((decode_varint(&mut table)?, decode_varint(&mut table)?));
        }
        if table.has_remaining() {
            return Err(PackError::InvalidFormat);
        }
        let shared = ImageDecoder::new(counts, image.clone(), offsets)?.share();
        let mut dec = shared.lock();
        dec.ext::<Restored>().fastcalls = self
            .registry
            .builtins
            .iter()
            .filter_map(|(name, b)| b.effect.fastcall().map(|f| (*name, f)))
            .collect();
        let (scope, program) =
            DecodeImage::with(&mut dec, || -> Result<_, PackError> {
                let mut table = instances_at;
                let cap = n_instances.min(image::PREALLOC_CAP);
                let mut instances = AHashMap::with_capacity(cap);
                let mut refs = AHashMap::with_capacity(cap);
                for _ in 0..n_instances {
                    let id = LambdaInstanceId::decode(&mut table)?;
                    let at = decode_varint(&mut table)?;
                    if !(heap_at as u64..table_at as u64).contains(&at) {
                        return Err(PackError::InvalidFormat);
                    }
                    instances.insert(id, at);
                    let len = decode_varint(&mut table)? as usize;
                    let Some(mut entry) = table.get(..len) else {
                        return Err(PackError::BufferShort);
                    };
                    refs.insert(id, InstanceRefs::decode(&mut entry)?);
                    if entry.has_remaining() {
                        return Err(PackError::InvalidFormat);
                    }
                    table = &table[len..];
                }
                image::decoding(|d| {
                    let restored = d.ext::<Restored>();
                    restored.instances = instances;
                    restored.instance_refs = triomphe::Arc::new(refs);
                });
                let p = profile::phase(Phase::ImageEnv);
                let env: Env = Pack::decode(&mut bytes)?;
                self.env = Env { ide: std::mem::take(&mut self.env.ide), ..env };
                drop(p);
                let p = profile::phase(Phase::ImageDefs);
                restore_tables(self, &mut bytes)?;
                drop(p);
                let _p = profile::phase(Phase::ImageNodes);
                let n = image::decode_count(&mut bytes, 2)?;
                nodes.reserve(n.min(image::PREALLOC_CAP));
                for _ in 0..n {
                    let id = ExprId::decode(&mut bytes)?;
                    let node = nodes::decode_node(self, &mut bytes)?;
                    nodes.push((id, node));
                }
                let scope = scope_decode(&mut bytes)?;
                let program = match bool::decode(&mut bytes)? {
                    true => Some(ProgramRoot::decode(&mut bytes)?),
                    false => None,
                };
                Ok((scope, program))
            })?;
        drop(dec);
        if bytes.has_remaining() {
            return Err(PackError::InvalidFormat);
        }
        self.fusion.install_restored().map_err(|e| {
            log::warn!("installing the image's kernels: {e:#}");
            let oom = e.chain().any(|c| {
                c.downcast_ref::<std::io::Error>()
                    .is_some_and(|io| io.kind() == std::io::ErrorKind::OutOfMemory)
            });
            match oom {
                true => PackError::Application(JIT_ARENA_OOM),
                false => PackError::InvalidFormat,
            }
        })?;
        Ok((shared, scope, program))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rt::GXRt;

    #[test]
    fn second_read_registration_is_refused() {
        let state = GXRt::new_state().expect("new_state");
        let image = state
            .write_registration(&[], &Scope::root(), None)
            .expect("write_registration");
        let mut target = GXRt::new_state().expect("target new_state");
        let first = target.view().read_registration(image.clone());
        assert!(first.is_ok(), "first read_registration failed: {:?}", first.err());
        let defs_after_first = target.lambda_defs.len();
        let second = target.view().read_registration(image);
        assert!(
            matches!(second, Err(PackError::Application(NOT_QUIESCENT))),
            "expected NOT_QUIESCENT on second read_registration, got {:?}",
            second.err()
        );
        assert_eq!(target.lambda_defs.len(), defs_after_first);
    }

    #[test]
    fn restored_defs_decode_body_spec_and_share_lazily() {
        use crate::{
            CFlag,
            expr::{Origin, parser},
            node::lambda::DefOrigin,
        };
        use enumflags2::BitFlags;

        let src = "{ \
             let f = |x: i64| { let a = x + 1; let b = a + 2; b }; \
             let g = |y: i64| { let c = y * 3; c }; \
             (f, g) \
             }";
        let exprs = parser::parse(Origin::unspecified(src)).expect("parse");
        let expr = exprs[0].clone();
        let mut state = GXRt::new_state().expect("new_state");
        let scope = Scope::root();
        let flags = BitFlags::from_flag(CFlag::FusionDisabled);
        let mut node =
            crate::compile(&mut state.view(), flags, &scope, expr).expect("compile");
        crate::check_and_fuse(&mut state.view(), flags, &mut node)
            .expect("check_and_fuse");
        let root_id = node.spec().id;
        let image = state
            .write_registration(&[(root_id, &node)], &scope, None)
            .expect("write_registration");

        let mut target = GXRt::new_state().expect("target new_state");
        let reg = target.view().read_registration(image).expect("read_registration");
        assert_eq!(reg.nodes.len(), 1);
        if let crate::NodeView::Block(b) = reg.nodes[0].1.view() {
            assert!(!b.spec.is_loaded(), "restored Block spec decoded eagerly");
            for child in b.children.iter() {
                if let crate::NodeView::Bind(bind) = child.view() {
                    assert!(!bind.spec.is_loaded(), "restored Bind spec decoded eagerly");
                }
            }
        }

        let defs: Vec<&LambdaDef> = target
            .lambda_defs
            .iter()
            .filter_map(|(_, v)| v.downcast_ref::<LambdaDef>())
            .collect();
        assert_eq!(defs.len(), 2, "expected f and g in restored lambda_defs");
        for def in &defs {
            let _ = (def.is_builtin(), def.is_collection(), def.builtin_name());
            let DefOrigin::Source { data, .. } = &def.origin else {
                panic!("expected source def");
            };
            assert!(!data.is_loaded(), "restored def source decoded eagerly");
            assert!(!def.shared.is_loaded(), "restored def BodyShare decoded eagerly");
            assert!(!def.table.is_loaded(), "restored def DefTables decoded eagerly");
        }

        // Formatting one definition decodes only that definition's source payload.
        let printed = format!("{:?}", defs[0]);
        assert!(printed.contains("i64"), "unexpected printed def: {printed}");
        let DefOrigin::Source { data: d0, .. } = &defs[0].origin else { unreachable!() };
        let DefOrigin::Source { data: d1, .. } = &defs[1].origin else { unreachable!() };
        assert!(d0.is_loaded(), "printed def should decode its source");
        assert!(!defs[0].shared.is_loaded(), "printing should not decode BodyShare");
        assert!(!defs[0].table.is_loaded(), "printing should not decode DefTables");
        assert!(!d1.is_loaded(), "unprinted sibling def should remain unloaded");
        assert!(
            !defs[1].shared.is_loaded(),
            "unprinted sibling share should remain unloaded"
        );

        // Re-imaging a partially-decoded restored session succeeds cleanly.
        let node_refs: Vec<(ExprId, &Node)> =
            reg.nodes.iter().map(|(id, n)| (*id, n)).collect();
        let image2 = target
            .write_registration(&node_refs, &scope, None)
            .expect("second write_registration");
        let mut target2 = GXRt::new_state().expect("target2 new_state");
        let mut reg2 =
            target2.view().read_registration(image2).expect("second read_registration");
        // Cycle-0 birth of restored definitions must not force uncalled
        // `DefTable`s to decode.
        for (_, n) in &mut reg2.nodes {
            let _ = n.update(&mut target2.view());
        }
        for (_, v) in target2.lambda_defs.iter() {
            if let Some(def) = v.downcast_ref::<LambdaDef>() {
                assert!(
                    !def.table.is_loaded(),
                    "cycle-0 Lambda::update decoded DefTable eagerly"
                );
            }
        }
    }

    #[tokio::test]
    async fn failed_read_registration_rolls_back_def_assertions_and_static_callees_joins()
    {
        use crate::{
            CFlag,
            expr::{Origin, VfsEntry, VfsResolver, parser},
        };
        use arcstr::literal;
        use enumflags2::BitFlags;

        let files: crate::expr::Resolvers =
            std::sync::Arc::from_iter([VfsResolver::new(ahash::AHashMap::from_iter([
                (
                    netidx_core::path::Path::from("/m.gxi"),
                    VfsEntry::from(literal!("val x: i64")),
                ),
                (
                    netidx_core::path::Path::from("/m.gx"),
                    VfsEntry::from(literal!("let x = 1")),
                ),
            ]))]);
        let src = "{ mod m; #[sync] let f = |n: i64| -> i64 n + m::x; f(1); \"SENTINEL_CORRUPT_ME\" }";
        let raw_expr = parser::parse(Origin::unspecified(src)).expect("parse")[0].clone();
        let expr = raw_expr.resolve_modules(&files, None).await.expect("resolve");
        let mut state = GXRt::new_state().expect("new_state");
        let scope = Scope::root();
        let flags = BitFlags::from_flag(CFlag::FusionDisabled);
        let mut node =
            crate::compile(&mut state.view(), flags, &scope, expr).expect("compile");
        crate::check_and_fuse(&mut state.view(), flags, &mut node)
            .expect("check_and_fuse");
        assert!(
            !state.def_assertions.lock().is_empty(),
            "#[sync] must record a DefAssertion"
        );
        assert!(
            state.static_callees.joined_len() > 0,
            "module interface must record a StaticCallees join"
        );
        let root_id = node.spec().id;
        let image = state
            .write_registration(&[(root_id, &node)], &scope, None)
            .expect("write_registration");

        // Corrupt the trailing sibling Constant node inside the Block so
        // `restore_tables` and `Module::image_decode` both succeed before
        // `Block::image_decode` errors and drops `Module` without `delete()`.
        let mut raw = image.to_vec();
        let sentinel = b"SENTINEL_CORRUPT_ME";
        let at = raw
            .windows(sentinel.len())
            .position(|w| w == sentinel)
            .expect("sentinel string in Constant body");
        // The byte immediately before the UTF-8 payload is its length varint (19);
        // overwriting it and the first sentinel bytes with invalid UTF-8 / huge len
        // fails Constant::image_decode cleanly.
        assert_eq!(raw[at - 1], sentinel.len() as u8);
        raw[at] = 0xff;
        raw[at + 1] = 0xfe;
        image::seal(&mut raw, MAGIC.len() + 1);
        let bad_image = Bytes::from(raw);

        let mut target = GXRt::new_state().expect("target new_state");
        let res = target.view().read_registration(bad_image);
        assert!(res.is_err(), "corrupt body must fail read_registration");
        assert!(
            target.def_assertions.lock().is_empty(),
            "failed read_registration leaked def_assertions: {:?}",
            *target.def_assertions.lock()
        );
        assert_eq!(
            target.static_callees.joined_len(),
            0,
            "failed read_registration leaked static_callees joins"
        );
    }
}
