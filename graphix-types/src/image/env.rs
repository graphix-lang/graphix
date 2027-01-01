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
        ImportEntry, Lexical, Map, ScopeNames, TraitDef, TypeDef, UseSite,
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
        let Bind { id, typ, doc, scope, name, pos, ori, binder, mutable } = self;
        id.encoded_len()
            + typ.encoded_len()
            + doc.encoded_len()
            + scope.encoded_len()
            + name.encoded_len()
            + pos_len(pos)
            + origin_len(ori)
            + binder.encoded_len()
            + mutable.encoded_len()
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let Bind { id, typ, doc, scope, name, pos, ori, binder, mutable } = self;
        id.encode(buf)?;
        typ.encode(buf)?;
        doc.encode(buf)?;
        scope.encode(buf)?;
        name.encode(buf)?;
        pos_encode(pos, buf)?;
        origin_encode(ori, buf)?;
        binder.encode(buf)?;
        mutable.encode(buf)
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
            mutable: Pack::decode(buf)?,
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

impl Pack for UseSite {
    fn encoded_len(&self) -> usize {
        pos_len(&self.pos) + origin_len(&self.ori)
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        pos_encode(&self.pos, buf)?;
        origin_encode(&self.ori, buf)
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        Ok(UseSite { pos: pos_decode(buf)?, ori: origin_decode(buf)? })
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
        typedefs_seeded: _,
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
        typedefs_seeded: _,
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

// XCR claude for claude: [risk/low] `nested_decode` shows each entry once per distinct
// map node, however many snapshots share it, so `all_seeded` sees only what this
// snapshot decodes first. A snapshot whose typedef nodes an earlier one decoded gets
// `typedefs_seeded` true while it holds an unseeded typedef, and
// `Env::seed_typedef_refs` under it then returns at once. The wrong flag is reproduced;
// no program was found that misbehaves, since a new typedef clears the flag. Fix: write
// the flag in the image, which the encoder knows, or start a decoded snapshot at false
// and let the first seed set it. Not in callable-fixes.patch. probe:
// design/review-2027-01-01/repro/callable-03-image-seeded.rs (callable-03)
// 2027-01-01 gemini: Changed `lexical_decode` to initialize `Lexical::typedefs_seeded`
// from `typedefs.is_empty()` instead of a per-decode callback flag, keeping the wire
// format unchanged so snapshots sharing decoded typedef map nodes stay unseeded until
// `Env::seed_typedef_refs` seeds them. Regression test:
// `image::env::test::lexical_decode_shared_typedef_nodes_stay_unseeded_and_seed`.
#[doc(hidden)]
pub fn lexical_decode(buf: &mut impl Buf) -> Result<Lexical, PackError> {
    let binds = nested_decode(buf, &|_, _| ())?;
    let modules = SharedSet::decode(buf)?.0;
    let typedefs = nested_decode(buf, &|name, td: &TypeDef| {
        if let crate::typ::Type::Abstract { id, .. } = td.def.typ() {
            id.named(name);
        }
    })?;
    let typedefs_seeded = Arc::new(AtomicBool::new(typedefs.is_empty()));
    Ok(Lexical {
        binds,
        modules,
        typedefs,
        typedefs_seeded,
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
            static_fns,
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
            + shared_map::relocated_set_len(static_fns.len(), static_fns.iter())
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
            static_fns,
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
        shared_map::relocated_set_encode(static_fns.len(), static_fns.iter(), buf)?;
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
            static_fns: RelocatedSet::decode(buf)?.0.into(),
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
#[path = "env_test.rs"]
mod test;
