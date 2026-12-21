use super::{Env, InputTables};
use crate::{
    TypSlice,
    expr::ModPath,
    typ::{AbstractId, ResolvedRef, Type, variance},
};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use nohash::IntSet;
use parking_lot::{Mutex, RwLock};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::sync::{OnceLock, Weak};
use triomphe::Arc;

#[derive(Debug, Default)]
pub(super) struct EphemeralOwners {
    pub(super) defs: SmallVec<[Weak<ResolvedRef>; 1]>,
    pub(super) inputs: SmallVec<[Weak<InputTables>; 1]>,
}

/// Ownership and RAII `ABSTRACT_NAMES` guard for a block-scoped abstract type:
/// lives on `AbstractRep` itself so `Env::clone` / `Saved::restore` rollbacks
/// share the guard atomically and call `AbstractId::load_gone` once when the
/// last `Arc<AbstractRep>` actually drops.
#[derive(Debug)]
pub(crate) struct EphemeralAbstract {
    id: AbstractId,
    pub(super) owners: RwLock<EphemeralOwners>,
}

/// Keeps block-scoped [`EphemeralAbstract`] registrations made during a
/// top-level input alive across rollbacks so lazy diagnostics holding their
/// `AbstractId` still format their names until those diagnostics drop.
#[derive(Clone, Debug, Default)]
pub struct EphemeralKeep(Arc<Mutex<Vec<Arc<EphemeralAbstract>>>>);

impl EphemeralKeep {
    pub fn new() -> Self {
        Self::default()
    }

    fn push(&self, eph: Arc<EphemeralAbstract>) {
        self.0.lock().push(eph);
    }

    fn is_empty(&self) -> bool {
        self.0.lock().is_empty()
    }
}

thread_local! {
    static ABSTRACTS: std::cell::RefCell<Option<EphemeralKeep>> =
        const { std::cell::RefCell::new(None) };
}

/// While this lives, block-scoped [`EphemeralAbstract`]s registered on this
/// thread are recorded in the guard's [`EphemeralKeep`].
#[must_use]
pub struct InAbstracts(Option<EphemeralKeep>);

impl InAbstracts {
    pub fn enter(keep: EphemeralKeep) -> Self {
        Self(ABSTRACTS.replace(Some(keep)))
    }

    pub(crate) fn enter_opt(keep: Option<EphemeralKeep>) -> Self {
        Self(ABSTRACTS.replace(keep))
    }
}

impl Drop for InAbstracts {
    fn drop(&mut self) {
        ABSTRACTS.replace(self.0.take());
    }
}

pub(crate) fn current_abstracts_slot() -> Option<EphemeralKeep> {
    ABSTRACTS.with_borrow(|slot| slot.clone())
}

/// The active input's [`EphemeralKeep`], or `None` when none is entered or no
/// ephemeral abstract has been registered in it.
pub fn current_abstracts() -> Option<EphemeralKeep> {
    ABSTRACTS.with_borrow(|slot| slot.as_ref().filter(|k| !k.is_empty()).cloned())
}

impl EphemeralAbstract {
    pub(super) fn new(
        id: AbstractId,
        name: &str,
        def: Weak<ResolvedRef>,
        input: Weak<InputTables>,
    ) -> Arc<Self> {
        id.named_by_load(name, None);
        let owners = EphemeralOwners {
            defs: SmallVec::from_iter([def]),
            inputs: SmallVec::from_iter([input]),
        };
        let eph = Arc::new(Self { id, owners: RwLock::new(owners) });
        ABSTRACTS.with_borrow(|slot| {
            if let Some(keep) = slot {
                keep.push(eph.clone());
            }
        });
        eph
    }

    pub(super) fn add_owner(&self, def: Weak<ResolvedRef>, input: Weak<InputTables>) {
        let mut owners = self.owners.write();
        owners.defs.retain(|w| w.strong_count() > 0);
        owners.inputs.retain(|w| w.strong_count() > 0);
        let dp = Weak::as_ptr(&def);
        if !owners.defs.iter().any(|w| Weak::as_ptr(w) == dp) {
            owners.defs.push(def);
        }
        let ip = Weak::as_ptr(&input);
        if !owners.inputs.iter().any(|w| Weak::as_ptr(w) == ip) {
            owners.inputs.push(input);
        }
    }

    pub(super) fn alive(&self) -> bool {
        let mut owners = self.owners.write();
        owners.defs.retain(|w| w.strong_count() > 0);
        owners.inputs.retain(|w| w.strong_count() > 0);
        !owners.defs.is_empty() || !owners.inputs.is_empty()
    }
}

impl Drop for EphemeralAbstract {
    fn drop(&mut self) {
        self.id.load_gone();
    }
}

#[derive(Debug, Clone)]
/// The representation of a Graphix-minted abstract type (`type T =
/// Abstract<rep>`), registered globally but consulted only where the
/// definition is visible, which gates `T(v)`, `x.0` and `T(x)`.
pub struct AbstractRep {
    pub scope: ModPath,
    pub name: ArcStr,
    /// The formals and their bounds, as the definition declares them.
    pub params: Arc<[(ArcStr, Option<Type>)]>,
    pub rep: Type,
    /// The definition is exported, so the constructor is usable
    /// wherever the type is; otherwise only inside `scope`.
    pub public: bool,
    /// The typedefs `rep` and the bounds name, owned from the check of
    /// the definition that registered it ([`Env::own_abstract_rep`]).
    pub(crate) named: Arc<OnceLock<Box<[std::sync::Arc<ResolvedRef>]>>>,
    /// Present for block-scoped declarations made inside an input; swept by
    /// [`Env::sweep_names`] once every owner and live reference is gone.
    pub(crate) ephemeral: Option<Arc<EphemeralAbstract>>,
}

impl AbstractRep {
    /// A fresh instance of the type: `(T<'a..>, rep['a..])` with the
    /// formals replaced by fresh type variables shared between the two,
    /// each bound as its formal is.
    pub fn instantiate(&self, id: AbstractId) -> (Type, Type) {
        let fresh: LPooled<Vec<Type>> =
            self.params.iter().map(|_| Type::empty_tvar()).collect();
        let known = self.formals(&fresh);
        for ((_, bound), cell) in self.params.iter().zip(fresh.iter()) {
            if let (Some(bound), Type::TVar(tv)) = (bound, cell) {
                tv.add_cell_constraint(bound.replace_tvars(&known))
            }
        }
        let rep = self.rep.replace_tvars(&known);
        (Type::Abstract { id, params: TypSlice::from_iter(fresh.iter().cloned()) }, rep)
    }

    /// The representation with the formals replaced by `params`.
    pub fn instantiate_with(&self, params: &[Type]) -> Type {
        self.rep.replace_tvars(&self.formals(params))
    }

    /// The parameters of the widest instance: each formal's concrete bound
    /// widened by variance, or `Any` for predicate/trait bounds and unbounded
    /// formals. Every instance's parameters are inside them.
    pub fn widest(&self, env: &Env) -> SmallVec<[Type; 4]> {
        if self.params.is_empty() {
            return SmallVec::new();
        }
        let mut cur: SmallVec<[Type; 4]> =
            self.params.iter().map(|_| Type::Any).collect();
        for _ in 0..self.params.len() {
            let known = self.formals(&cur);
            let next: SmallVec<[Type; 4]> = self
                .params
                .iter()
                .map(|(_, bound)| match bound {
                    None => Type::Any,
                    Some(b) if b.is_predicate() || b.is_trait_ref(env) => Type::Any,
                    Some(b) => variance::held_at_every(env, b, &known),
                })
                .collect();
            let unchanged = cur.len() == next.len()
                && cur.iter().zip(next.iter()).all(|(a, b)| a.eq_with_defs_in(b, env));
            cur = next;
            if unchanged {
                break;
            }
        }
        cur
    }

    /// Whether the representation at the widest instance holds it at
    /// every instance: it meets each parameter covariantly or not at all,
    /// never under a writable reference, a function's argument or an
    /// abstract type's parameter, and each formal's bound is covariant in
    /// the formals and satisfied by the widened parameters.
    pub fn widest_holds_each(&self, env: &Env) -> bool {
        let formals: SmallVec<[ArcStr; 4]> =
            self.params.iter().map(|(name, _)| name.clone()).collect();
        if !variance::covariant_in(env, &self.rep, &formals) {
            return false;
        }
        let widest = self.widest(env);
        let known = self.formals(&widest);
        self.params.iter().zip(widest.iter()).all(|((_, bound), w)| match bound {
            None => true,
            Some(b) => {
                variance::covariant_in(env, b, &formals)
                    && b.replace_tvars(&known).decided_holds(env, w).unwrap_or(false)
            }
        })
    }

    /// The representation as every instance's fits it, which a value
    /// whose instance is not known is read at
    /// ([`variance::held_at_every`]): the widest instance's where
    /// [`Self::widest_holds_each`].
    pub fn at_any_instance(&self, env: &Env) -> Type {
        variance::held_at_every(env, &self.rep, &self.formals(&self.widest(env)))
    }

    fn formals(&self, params: &[Type]) -> LPooled<AHashMap<ArcStr, Type>> {
        self.params
            .iter()
            .map(|(name, _)| name.clone())
            .zip(params.iter().cloned())
            .collect()
    }
}

pub(super) fn collect_candidate_abstracts(
    t: &Type,
    candidates: &IntSet<AbstractId>,
    pinned: &mut IntSet<AbstractId>,
    seen: &mut crate::typ::PinnedNodeSet,
    seen_defs: &mut AHashSet<crate::typ::TypeDefId>,
) {
    if pinned.len() == candidates.len() {
        return;
    }
    crate::stack::ensure_sufficient(|| match t {
        Type::Abstract { id, params } => {
            if candidates.contains(id) {
                pinned.insert(*id);
            }
            for p in params.iter() {
                collect_candidate_abstracts(p, candidates, pinned, seen, seen_defs);
            }
        }
        Type::Rigid(r) => {
            if seen.insert_id(r.slot_addr()) {
                for c in r.bounds().iter() {
                    collect_candidate_abstracts(c, candidates, pinned, seen, seen_defs);
                }
                for l in r.lower().iter() {
                    collect_candidate_abstracts(l, candidates, pinned, seen, seen_defs);
                }
            }
        }
        Type::Settled(s) => {
            if seen.visit_node(t) {
                collect_candidate_abstracts(&s.typ, candidates, pinned, seen, seen_defs);
                for a in s.above.iter() {
                    collect_candidate_abstracts(a, candidates, pinned, seen, seen_defs);
                }
            }
        }
        Type::Scheme(sr) => {
            if seen.insert_id(sr.slot_addr()) {
                for c in sr.bounds().iter() {
                    collect_candidate_abstracts(c, candidates, pinned, seen, seen_defs);
                }
                for l in sr.lower().iter() {
                    collect_candidate_abstracts(l, candidates, pinned, seen, seen_defs);
                }
            }
        }
        Type::TVar(tv) => {
            let parts = seen.insert_id(tv.cell_addr()).then(|| {
                tv.peek(|c| {
                    (
                        c.binding.clone(),
                        SmallVec::<[Type; 1]>::from(c.above.all()),
                        c.lower.clone(),
                    )
                })
            });
            if let Some((binding, above, lower)) = parts {
                if let Some(b) = binding {
                    collect_candidate_abstracts(&b, candidates, pinned, seen, seen_defs);
                }
                for c in above.iter() {
                    collect_candidate_abstracts(c, candidates, pinned, seen, seen_defs);
                }
                for l in lower.iter() {
                    collect_candidate_abstracts(l, candidates, pinned, seen, seen_defs);
                }
            }
        }
        Type::Ref(tr) => {
            if let Some(r) = tr.resolved()
                && seen_defs.insert(r.def_key())
            {
                collect_candidate_abstracts(r.typ(), candidates, pinned, seen, seen_defs);
                for (_, c) in r.params().iter() {
                    if let Some(c) = c {
                        collect_candidate_abstracts(
                            c, candidates, pinned, seen, seen_defs,
                        );
                    }
                }
            }
            for p in tr.params.iter() {
                collect_candidate_abstracts(p, candidates, pinned, seen, seen_defs);
            }
        }
        other => {
            if !seen.visit_node(other) {
                return;
            }
            other.for_each_child(&mut |c| {
                collect_candidate_abstracts(c, candidates, pinned, seen, seen_defs)
            });
        }
    })
}
