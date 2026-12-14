//! The environment under an image: every map with its sharing, the
//! records that carry a position and an origin by hand (a foreign
//! position type and a shared origin), the rest derived.

use super::{
    self as image, origin_decode, origin_encode, origin_len, pos_decode, pos_encode,
    pos_len,
};
use crate::{
    BindId,
    env::{
        AbstractRep, ActiveLoads, Bind, BlockNames, BlockType, BlockTypes, Env, ImplDef,
        ImportEntry, Lexical, Map, ScopeNames, TraitDef, TypeDef,
    },
    expr::ModPath,
    shared_map::{self, RelocatedMap, RelocatedSet, SharedMap, SharedSet},
    typ::{AbstractId, Type},
};
use bytes::{Buf, BufMut};
use compact_str::CompactString;
use netidx_core::pack::{Pack, PackError, encode_varint, varint_len};
use std::sync::{
    OnceLock,
    atomic::{AtomicBool, Ordering},
};
use triomphe::Arc;

impl Pack for Bind {
    fn encoded_len(&self) -> usize {
        let Bind { id, typ, doc, scope, name, pos, ori, binder } = self;
        id.encoded_len()
            + typ.encoded_len()
            + doc.encoded_len()
            + scope.encoded_len()
            + name.encoded_len()
            + pos_len(pos)
            + origin_len(ori)
            + binder.encoded_len()
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let Bind { id, typ, doc, scope, name, pos, ori, binder } = self;
        id.encode(buf)?;
        typ.encode(buf)?;
        doc.encode(buf)?;
        scope.encode(buf)?;
        name.encode(buf)?;
        pos_encode(pos, buf)?;
        origin_encode(ori, buf)?;
        binder.encode(buf)
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        Ok(Bind {
            id: Pack::decode(buf)?,
            typ: Pack::decode(buf)?,
            doc: Pack::decode(buf)?,
            scope: Pack::decode(buf)?,
            name: Pack::decode(buf)?,
            pos: pos_decode(buf)?,
            ori: origin_decode(buf)?,
            binder: Pack::decode(buf)?,
        })
    }
}

impl Pack for TypeDef {
    fn encoded_len(&self) -> usize {
        let TypeDef { def, rep, doc, seeded } = self;
        image::resolved_len(def)
            + rep.encoded_len()
            + doc.encoded_len()
            + seeded.load(Ordering::Relaxed).encoded_len()
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let TypeDef { def, rep, doc, seeded } = self;
        image::resolved_encode(def, buf)?;
        rep.encode(buf)?;
        doc.encode(buf)?;
        seeded.load(Ordering::Relaxed).encode(buf)
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        Ok(TypeDef {
            def: image::resolved_decode(buf)?,
            rep: Pack::decode(buf)?,
            doc: Pack::decode(buf)?,
            seeded: Arc::new(AtomicBool::new(bool::decode(buf)?)),
        })
    }
}

/// The live entries: a dead one names nothing a restored session holds.
impl Pack for BlockTypes {
    fn encoded_len(&self) -> usize {
        let live = self.live_under("/");
        varint_len(live.len() as u64)
            + live
                .iter()
                .map(|(name, bt)| {
                    let def = bt.def.upgrade().expect("live");
                    name.encoded_len()
                        + bt.scope.encoded_len()
                        + image::resolved_len(&def)
                        + bt.seeded.load(Ordering::Relaxed).encoded_len()
                })
                .sum::<usize>()
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let live = self.live_under("/");
        encode_varint(live.len() as u64, buf);
        for (name, bt) in live.iter() {
            let def = bt.def.upgrade().expect("live");
            name.encode(buf)?;
            bt.scope.encode(buf)?;
            image::resolved_encode(&def, buf)?;
            bt.seeded.load(Ordering::Relaxed).encode(buf)?;
        }
        Ok(())
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let n = image::decode_count(buf, 6)?;
        let mut entries = Vec::with_capacity(n.min(image::PREALLOC_CAP));
        for _ in 0..n {
            let name = CompactString::decode(buf)?;
            let scope = ModPath::decode(buf)?;
            let resolved = image::resolved_decode(buf)?;
            if let Type::Abstract { id, .. } = resolved.typ() {
                id.named(&name);
            }
            let def = std::sync::Arc::downgrade(&resolved);
            let seeded = Arc::new(AtomicBool::new(bool::decode(buf)?));
            entries.push((name, BlockType { scope, def, seeded }));
        }
        Ok(BlockTypes::from_entries(entries))
    }
}

/// The typedefs a representation names travel with it, so a restored
/// one keeps its names resolved.
impl Pack for AbstractRep {
    fn encoded_len(&self) -> usize {
        let AbstractRep { scope, name, params, rep, public, named, ephemeral: _ } = self;
        let named = named.get().map(|n| &n[..]).unwrap_or(&[]);
        scope.encoded_len()
            + name.encoded_len()
            + params.encoded_len()
            + rep.encoded_len()
            + public.encoded_len()
            + varint_len(named.len() as u64)
            + named.iter().map(image::resolved_len).sum::<usize>()
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let AbstractRep { scope, name, params, rep, public, named, ephemeral: _ } = self;
        let named = named.get().map(|n| &n[..]).unwrap_or(&[]);
        scope.encode(buf)?;
        name.encode(buf)?;
        params.encode(buf)?;
        rep.encode(buf)?;
        public.encode(buf)?;
        encode_varint(named.len() as u64, buf);
        for r in named {
            image::resolved_encode(r, buf)?;
        }
        Ok(())
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let (scope, name) = (Pack::decode(buf)?, Pack::decode(buf)?);
        let (params, rep, public) =
            (Pack::decode(buf)?, Pack::decode(buf)?, Pack::decode(buf)?);
        let n = image::decode_count(buf, 2)?;
        let mut named = Vec::with_capacity(n.min(image::PREALLOC_CAP));
        for _ in 0..n {
            named.push(image::resolved_decode(buf)?);
        }
        let named = named.into_boxed_slice();
        let named = match named.is_empty() {
            true => OnceLock::new(),
            false => OnceLock::from(named),
        };
        Ok(AbstractRep {
            scope,
            name,
            params,
            rep,
            public,
            named: Arc::new(named),
            ephemeral: None,
        })
    }
}

impl Pack for ImportEntry {
    fn encoded_len(&self) -> usize {
        let ImportEntry { scope, name, keyword_anchored, pos, ori, name_at: _, used: _ } =
            self;
        scope.encoded_len()
            + name.encoded_len()
            + keyword_anchored.encoded_len()
            + pos_len(pos)
            + origin_len(ori)
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let ImportEntry { scope, name, keyword_anchored, pos, ori, name_at: _, used: _ } =
            self;
        scope.encode(buf)?;
        name.encode(buf)?;
        keyword_anchored.encode(buf)?;
        pos_encode(pos, buf)?;
        origin_encode(ori, buf)
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        Ok(ImportEntry {
            scope: Pack::decode(buf)?,
            name: Pack::decode(buf)?,
            keyword_anchored: Pack::decode(buf)?,
            pos: pos_decode(buf)?,
            ori: origin_decode(buf)?,
            name_at: crate::expr::WrittenAt::NOWHERE.0,
            used: Arc::new(AtomicBool::new(false)),
        })
    }
}

impl Pack for TraitDef {
    fn encoded_len(&self) -> usize {
        let TraitDef {
            id,
            name,
            scope,
            path,
            methods,
            anchor,
            hole,
            supers,
            sealed,
            doc,
            pos,
            ori,
        } = self;
        id.encoded_len()
            + name.encoded_len()
            + scope.encoded_len()
            + path.encoded_len()
            + methods.encoded_len()
            + anchor.encoded_len()
            + hole.encoded_len()
            + supers.encoded_len()
            + sealed.encoded_len()
            + doc.encoded_len()
            + pos_len(pos)
            + origin_len(ori)
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let TraitDef {
            id,
            name,
            scope,
            path,
            methods,
            anchor,
            hole,
            supers,
            sealed,
            doc,
            pos,
            ori,
        } = self;
        id.encode(buf)?;
        name.encode(buf)?;
        scope.encode(buf)?;
        path.encode(buf)?;
        methods.encode(buf)?;
        anchor.encode(buf)?;
        hole.encode(buf)?;
        supers.encode(buf)?;
        sealed.encode(buf)?;
        doc.encode(buf)?;
        pos_encode(pos, buf)?;
        origin_encode(ori, buf)
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        Ok(TraitDef {
            id: Pack::decode(buf)?,
            name: Pack::decode(buf)?,
            scope: Pack::decode(buf)?,
            path: Pack::decode(buf)?,
            methods: Pack::decode(buf)?,
            anchor: Pack::decode(buf)?,
            hole: Pack::decode(buf)?,
            supers: Pack::decode(buf)?,
            sealed: Pack::decode(buf)?,
            doc: Pack::decode(buf)?,
            pos: pos_decode(buf)?,
            ori: origin_decode(buf)?,
        })
    }
}

impl Pack for ImplDef {
    fn encoded_len(&self) -> usize {
        let ImplDef {
            trait_id,
            trait_anchor,
            target,
            params,
            scope,
            methods,
            declared,
            load: _,
            pos,
            ori,
        } = self;
        trait_id.encoded_len()
            + trait_anchor.encoded_len()
            + target.encoded_len()
            + params.encoded_len()
            + scope.encoded_len()
            + SharedMap(methods.clone()).encoded_len()
            + declared.encoded_len()
            + pos_len(pos)
            + origin_len(ori)
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let ImplDef {
            trait_id,
            trait_anchor,
            target,
            params,
            scope,
            methods,
            declared,
            load,
            pos,
            ori,
        } = self;
        if load.is_some() {
            return Err(PackError::InvalidFormat);
        }
        trait_id.encode(buf)?;
        trait_anchor.encode(buf)?;
        target.encode(buf)?;
        params.encode(buf)?;
        scope.encode(buf)?;
        SharedMap(methods.clone()).encode(buf)?;
        declared.encode(buf)?;
        pos_encode(pos, buf)?;
        origin_encode(ori, buf)
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        Ok(ImplDef {
            trait_id: Pack::decode(buf)?,
            trait_anchor: Pack::decode(buf)?,
            target: Pack::decode(buf)?,
            params: Pack::decode(buf)?,
            scope: Pack::decode(buf)?,
            methods: SharedMap::decode(buf)?.0,
            declared: Pack::decode(buf)?,
            load: None,
            pos: pos_decode(buf)?,
            ori: origin_decode(buf)?,
        })
    }
}

/// A scope-keyed map of name-keyed maps, shared at both levels.
type Nested<V> = Map<ModPath, Map<CompactString, V>>;

fn nested_encode<V, B: BufMut>(m: &Nested<V>, buf: &mut B) -> Result<(), PackError>
where
    V: Pack + Clone + Send + Sync + 'static,
{
    shared_map::map_encode(m, buf, &mut |scope, inner, buf| {
        scope.encode(buf)?;
        shared_map::map_encode(inner, buf, &mut |name, v, buf| {
            name.encode(buf)?;
            v.encode(buf)
        })
    })
}

/// `decoded` sees each entry as its map node decodes: once per distinct
/// node, however many snapshots share it.
fn nested_decode<V, B: Buf>(
    buf: &mut B,
    decoded: &dyn Fn(&str, &V),
) -> Result<Nested<V>, PackError>
where
    V: Pack + Clone + Send + Sync + 'static,
{
    shared_map::map_decode(buf, &mut |buf| {
        let scope = ModPath::decode(buf)?;
        let inner = shared_map::map_decode(buf, &mut |buf| {
            let (name, v) = (CompactString::decode(buf)?, V::decode(buf)?);
            decoded(&name, &v);
            Ok((name, v))
        })?;
        Ok((scope, inner))
    })
}

/// A definition's or a module's snapshot: only the lexical fields are
/// ever read from it (`Env::swap_lexical`), so only they travel.
pub(crate) fn lexical_len(lex: &Lexical) -> usize {
    let Lexical {
        binds,
        modules,
        typedefs,
        traits,
        block_names,
        load: _,
        input: _,
        open: _,
        kept: _,
    } = lex;
    shared_map::map_len(binds)
        + SharedSet(modules.clone()).encoded_len()
        + shared_map::map_len(typedefs)
        + shared_map::map_len(traits)
        + shared_map::map_len(block_names)
}

#[doc(hidden)]
pub fn lexical_encode(lex: &Lexical, buf: &mut impl BufMut) -> Result<(), PackError> {
    let Lexical {
        binds,
        modules,
        typedefs,
        traits,
        block_names,
        load,
        input: _,
        open: _,
        kept,
    } = lex;
    // a load happens in a cycle, and an impl is kept in one: an image is
    // written before any
    if !load.is_empty() || kept.is_some() {
        return Err(PackError::InvalidFormat);
    }
    nested_encode(binds, buf)?;
    SharedSet(modules.clone()).encode(buf)?;
    nested_encode(typedefs, buf)?;
    nested_encode(traits, buf)?;
    shared_map::map_encode(block_names, buf, &mut |scope, bn, buf| {
        scope.encode(buf)?;
        shared_map::map_encode(&bn.names, buf, &mut |name, v, buf| {
            name.encode(buf)?;
            v.encode(buf)
        })
    })
}

#[doc(hidden)]
pub fn lexical_decode(buf: &mut impl Buf) -> Result<Lexical, PackError> {
    Ok(Lexical {
        binds: nested_decode(buf, &|_, _| ())?,
        modules: SharedSet::decode(buf)?.0,
        typedefs: nested_decode(buf, &|name, td: &TypeDef| {
            if let crate::typ::Type::Abstract { id, .. } = td.def.typ() {
                id.named(name);
            }
        })?,
        traits: nested_decode(buf, &|_, _| ())?,
        block_names: shared_map::map_decode(buf, &mut |buf| {
            let scope = ModPath::decode(buf)?;
            let names = shared_map::map_decode(buf, &mut |buf| {
                Ok((CompactString::decode(buf)?, <()>::decode(buf)?))
            })?;
            Ok((scope, Arc::new(BlockNames { names, owners: smallvec::SmallVec::new() })))
        })?,
        load: ActiveLoads::default(),
        input: crate::image::decoding(|d| d.input_hold()),
        open: Map::default(),
        kept: None,
    })
}

/// The lexical part, then the global registries. The IDE mode is runtime
/// configuration, not session state: a restored environment has none,
/// and its runtime supplies its own.
impl Pack for Env {
    fn encoded_len(&self) -> usize {
        let Env {
            by_id,
            byref_chain,
            lexical,
            names,
            abstract_reps,
            trait_defs,
            trait_gens: _,
            trait_methods,
            trait_anchors,
            impls,
            // none before a program's first cycle, when an image is written
            kept_traits: _,
            kept_impls: _,
            poly_binds,
            package_roots,
            package_overrides: _,
            block_types,
            ide: _,
            unsettled: _,
            hidden_impls: _,
            recorded: _,
            core_errchain: _,
        } = self;
        lexical_len(lexical)
            + RelocatedMap((**by_id).clone()).encoded_len()
            + RelocatedMap((**byref_chain).clone()).encoded_len()
            + SharedMap((**names).clone()).encoded_len()
            + SharedMap((**abstract_reps).clone()).encoded_len()
            + SharedMap((**trait_defs).clone()).encoded_len()
            + RelocatedMap((**trait_methods).clone()).encoded_len()
            + RelocatedMap((**trait_anchors).clone()).encoded_len()
            + SharedMap((**impls).clone()).encoded_len()
            + shared_map::relocated_set_len(poly_binds.len(), poly_binds.iter())
            + shared_map::set_map_len(package_roots.as_map())
            + block_types.encoded_len()
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let Env {
            by_id,
            byref_chain,
            lexical,
            names,
            abstract_reps,
            trait_defs,
            trait_gens: _,
            trait_methods,
            trait_anchors,
            impls,
            // none before a program's first cycle, when an image is written
            kept_traits: _,
            kept_impls: _,
            poly_binds,
            package_roots,
            package_overrides: _,
            block_types,
            ide: _,
            unsettled: _,
            hidden_impls: _,
            recorded: _,
            core_errchain: _,
        } = self;
        lexical_encode(lexical, buf)?;
        RelocatedMap((**by_id).clone()).encode(buf)?;
        RelocatedMap((**byref_chain).clone()).encode(buf)?;
        SharedMap((**names).clone()).encode(buf)?;
        SharedMap((**abstract_reps).clone()).encode(buf)?;
        SharedMap((**trait_defs).clone()).encode(buf)?;
        RelocatedMap((**trait_methods).clone()).encode(buf)?;
        RelocatedMap((**trait_anchors).clone()).encode(buf)?;
        SharedMap((**impls).clone()).encode(buf)?;
        shared_map::relocated_set_encode(poly_binds.len(), poly_binds.iter(), buf)?;
        shared_map::set_map_encode(package_roots.as_map(), buf)?;
        block_types.encode(buf)
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let mut lexical = lexical_decode(buf)?;
        lexical.input = None;
        let hold = crate::image::decoding(|d| d.input_hold());
        let by_id = RelocatedMap::<BindId, Arc<Bind>>::decode(buf)?.0.into();
        let byref_chain = RelocatedMap::decode(buf)?.0.into();
        let names = shared_map::map_decode(buf, &mut |buf| {
            let scope = ModPath::decode(buf)?;
            let mut sn = ScopeNames::decode(buf)?;
            if let Some(hold) = &hold {
                if &*scope.0 == "/" {
                    hold.set_root(sn.clone());
                } else {
                    sn.input = Some(hold.downgrade());
                }
            }
            Ok((scope, sn))
        })?
        .into();
        if let Some(hold) = &hold {
            hold.mark_root_ready();
        }
        let mut env = Env {
            by_id,
            byref_chain,
            names,
            abstract_reps: shared_map::map_decode(buf, &mut |buf| {
                let id = AbstractId::decode(buf)?;
                let rep = Arc::<AbstractRep>::decode(buf)?;
                id.named(&rep.name);
                Ok((id, rep))
            })?
            .into(),
            trait_defs: SharedMap::decode(buf)?.0.into(),
            trait_methods: RelocatedMap::decode(buf)?.0.into(),
            trait_anchors: RelocatedMap::decode(buf)?.0.into(),
            impls: SharedMap::decode(buf)?.0.into(),
            poly_binds: RelocatedSet::decode(buf)?.0.into(),
            package_roots: SharedSet::decode(buf)?.0.into(),
            block_types: BlockTypes::decode(buf)?,
            lexical,
            ..Env::default()
        };
        env.core_errchain = env.capture_core_errchain();
        Ok(env)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        GcSlice, SourcePosition,
        expr::Origin,
        image::{DecodeImage, EncodeImage, ImageBuf, ImageDecoder, ImageEncoder},
        typ::ResolvedRef,
    };
    use arcstr::literal;
    use netidx_value::Typ;

    /// Decoding `Env` restores `ABSTRACT_NAMES` for abstract types that left
    /// `lexical.typedefs` (block-scoped or module-private inside lazy callees)
    /// and survive only in `abstract_reps` or `block_types`.
    #[test]
    fn env_decode_restores_block_and_private_abstract_names() {
        let id_rep = AbstractId::from_inner(0x5a71_0000_0000_0001);
        let id_bt = AbstractId::from_inner(0x5a71_0000_0000_0002);
        assert!(id_rep.name().is_none());
        assert!(id_bt.name().is_none());

        let mut env = Env::default();
        let rep = AbstractRep {
            scope: ModPath::from(["m"]),
            name: literal!("PrivateSecret"),
            params: Arc::from_iter([]),
            rep: Type::Primitive(Typ::I64.into()),
            public: false,
            named: Arc::new(OnceLock::new()),
            ephemeral: None,
        };
        env.abstract_reps.insert(id_rep, Arc::new(rep));

        let block_scope = ModPath::from(["#do0"]);
        let bt_resolved = std::sync::Arc::new(ResolvedRef::new(
            block_scope.clone(),
            SourcePosition::default(),
            Arc::new(Origin::default()),
            Arc::from_iter([]),
            Type::Abstract { id: id_bt, params: GcSlice::from_iter([]) },
        ));
        env.block_types = BlockTypes::from_entries([(
            CompactString::from("BlockOpaque"),
            BlockType {
                scope: block_scope,
                def: std::sync::Arc::downgrade(&bt_resolved),
                seeded: Arc::new(AtomicBool::new(false)),
            },
        )]);

        let mut enc = ImageEncoder::new();
        let measured = EncodeImage::with(&mut enc, || env.encoded_len());
        let mut buf = EncodeImage::with(&mut enc, || {
            let mut buf = ImageBuf::with_capacity(measured);
            env.encode(&mut buf).unwrap();
            buf
        });
        assert_eq!(buf.len(), measured);
        let offsets = enc.finish(&mut buf);
        let image = buf.freeze();

        // Still unnamed before decode (simulates a fresh process restoring the image).
        assert!(id_rep.name().is_none());
        assert!(id_bt.name().is_none());

        let mut dec = ImageDecoder::new(enc.counts(), image.clone(), offsets).unwrap();
        let restored = DecodeImage::with(&mut dec, || {
            let mut slice = &image[..measured];
            let env = Env::decode(&mut slice).unwrap();
            assert!(!slice.has_remaining());
            env
        });
        assert!(restored.abstract_reps.contains_key(&id_rep));
        assert_eq!(id_rep.name().as_deref(), Some("PrivateSecret"));
        assert_eq!(id_bt.name().as_deref(), Some("BlockOpaque"));
        assert_eq!(
            format!("{}", Type::Abstract { id: id_rep, params: GcSlice::from_iter([]) }),
            "PrivateSecret"
        );
        assert_eq!(
            format!("{}", Type::Abstract { id: id_bt, params: GcSlice::from_iter([]) }),
            "BlockOpaque"
        );
        drop(bt_resolved);
    }

    #[test]
    fn env_decode_attaches_shared_input_hold_for_displace_and_root() {
        let mut env = Env::default();
        let outer = env.enter_input();
        let root = ModPath::root();
        let m = ModPath::from(["m"]);
        let a = ModPath::from(["a"]);
        let pos = SourcePosition::default();
        let ori = Arc::new(Origin::default());
        let bind_a = env
            .bind_variable(&a, "v", Type::Primitive(Typ::I64.into()), pos, ori.clone())
            .id;
        let mk_imp = |scope: &ModPath, name: &str| ImportEntry {
            scope: scope.clone(),
            name: name.into(),
            keyword_anchored: false,
            pos,
            ori: ori.clone(),
            name_at: pos,
            used: Arc::new(AtomicBool::new(false)),
        };
        env.import(&root, "v", mk_imp(&a, "v"), true).unwrap();
        env.import(&m, "v", mk_imp(&a, "v"), false).unwrap();
        let saved_lexical = env.lexical.clone();
        env.leave_input(outer);

        let mut enc = ImageEncoder::new();
        let measured = EncodeImage::with(&mut enc, || {
            env.encoded_len() + super::lexical_len(&saved_lexical)
        });
        let mut buf = EncodeImage::with(&mut enc, || {
            let mut buf = ImageBuf::with_capacity(measured);
            env.encode(&mut buf).unwrap();
            super::lexical_encode(&saved_lexical, &mut buf).unwrap();
            buf
        });
        assert_eq!(buf.len(), measured);
        let offsets = enc.finish(&mut buf);
        let image = buf.freeze();

        let mut dec = ImageDecoder::new(enc.counts(), image.clone(), offsets).unwrap();
        let (mut restored, restored_lex) = DecodeImage::with(&mut dec, || {
            let mut slice = &image[..measured];
            let e = Env::decode(&mut slice).unwrap();
            let l = super::lexical_decode(&mut slice).unwrap();
            assert!(!slice.has_remaining());
            (e, l)
        });

        assert!(restored.lexical.input.is_none());
        assert!(restored_lex.input.is_some());
        assert!(restored.names.get(&m).unwrap().input.is_some());
        let relocated_a =
            restored.lookup_bind(&a, &ModPath::from(["v"])).unwrap().unwrap().1.id;

        // Static module delete clears `m` with a fresh dummy InputHold, displacing
        // `m`'s ScopeNames into the shared decoder InputHold so surviving views
        // still resolve `v` in `m`.
        restored.clear_names_under(&m, Some(&crate::env::InputHold::default()));
        assert!(restored.names.get(&m).is_none());
        let mut view = restored.clone();
        view.lexical = restored_lex.clone();
        assert_eq!(
            view.lookup_bind(&m, &ModPath::from(["v"])).unwrap().unwrap().1.id,
            relocated_a
        );

        // A later input replacing `/` imports does not mutate the restored view's `/`.
        let b = ModPath::from(["b"]);
        let bind_b = restored
            .bind_variable(&b, "v", Type::Primitive(Typ::String.into()), pos, ori.clone())
            .id;
        let outer2 = restored.enter_input();
        restored.import(&root, "v", mk_imp(&b, "v"), true).unwrap();
        assert_eq!(
            restored.lookup_bind(&root, &ModPath::from(["v"])).unwrap().unwrap().1.id,
            bind_b
        );
        let mut view = restored.clone();
        view.lexical = restored_lex;
        assert_eq!(
            view.lookup_bind(&root, &ModPath::from(["v"])).unwrap().unwrap().1.id,
            relocated_a
        );
        let _ = bind_a;
        restored.leave_input(outer2);
    }
}
