//! Sound admission check for untyped external values entering typed runtime slots
//! (`GX::admits`, `check_args`, place patches in `GX::deliver`, debugger `Command::Set`).
//!
//! Keeps `Type::Any` open, rejects `Type::Bottom` and unbound `TVar`s, checks
//! `LambdaDef::typ` for `Type::Fn`, checks `GxAbstract` type parameters and Rust
//! abstract UUIDs, and verifies `Type::ByRef` mutability and referent type against
//! both the runtime `Keep` metadata and (when available) the static source type.

use crate::{
    TypArc, TypSlice,
    abstract_value::GxAbstract,
    env::Env,
    list,
    node::lambda::LambdaDef,
    reference, rep,
    stack::ensure_sufficient,
    typ::{
        AbstractId, FnType, Mutability, Type, TypeDefId, bounds,
        tvar::{AtLevel, Level, current_level},
    },
};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{borrow::Cow, collections::hash_map::Entry};

type RefKey = (TypeDefId, usize);

#[derive(Clone, Copy)]
enum Met {
    OnPath,
    Decided(bool),
}

#[derive(Default)]
struct AdmitHist {
    expanded: LPooled<AHashMap<RefKey, (TypSlice<Type>, Option<Type>)>>,
    met: LPooled<AHashMap<(RefKey, usize, u64), Met>>,
    cuts: usize,
    next_src_id: u64,
}

impl AdmitHist {
    // CR claude for claude: [bug/medium] With a source type (a debugger `set`) every
    // child gets a fresh id here, and the id is part of the `met` key, so the memo
    // never hits: a union whose members share a leading component (struct kinds that
    // all have `children`) walks the shared child again for each member it tries.
    // `combine_src` also keeps equal parts, so the source type of a recursive child
    // multiplies at each level. A `set` of a binary tree of three struct kinds takes
    // 1.7 s at depth 8 and 56 s at depth 10, all on the runtime's thread, and at depth
    // 16 it runs the program out of memory; an evaluated `<-` of the same tree is
    // immediate. Give equal source types the same id and drop equal parts in
    // `combine_src` (both are needed), and pin a deep value of such a union in
    // admit_test.rs. probe: design/review-2026-12-26/repro/c-rt-admit-exponential.sh
    // (c-rt-01)
    fn next_src(&mut self, has_src: bool) -> u64 {
        if !has_src {
            0
        } else {
            self.next_src_id += 1;
            self.next_src_id
        }
    }
}

fn app_filled(ctor: &Type, arg: &Type) -> Option<Type> {
    ctor.with_deref(|c| match c {
        None | Some(Type::TVar(_)) => None,
        Some(c) => c.fill_hole(arg),
    })
}

fn has_open_in_data(t: &Type) -> bool {
    fn go(t: &Type, seen: &mut AHashSet<usize>) -> bool {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                if !seen.insert(tv.cell_addr()) {
                    return false;
                }
                match tv.binding() {
                    Some(b) => go(&b, seen),
                    None => true,
                }
            }
            Type::Settled(s) => go(&s.typ, seen),
            Type::Rigid(_) | Type::Scheme(_) => true,
            Type::Fn(_)
            | Type::Any
            | Type::Bottom
            | Type::Param(_)
            | Type::Local(_)
            | Type::Hole
            | Type::Bound(_)
            | Type::Primitive(_) => false,
            Type::Array(inner)
            | Type::List(inner)
            | Type::Error(inner)
            | Type::ByRef(_, inner) => go(inner, seen),
            Type::Map(m) => go(&m.key, seen) || go(&m.value, seen),
            Type::App(c, a) => go(c, seen) || go(a, seen),
            Type::Tuple(ts) | Type::Set(ts) | Type::Variant(_, ts, _) => {
                ts.iter().any(|c| go(c, seen))
            }
            Type::Struct(fs) => fs.iter().any(|(_, c, _)| go(c, seen)),
            Type::Ref(tr) => tr.params.iter().any(|c| go(c, seen)),
            Type::Abstract { params, .. } => params.iter().any(|c| go(c, seen)),
        })
    }
    go(t, &mut LPooled::take())
}

fn types_subtyped_strict(env: &Env, sup: &Type, sub: &Type, rigid_sub: bool) -> bool {
    let _level = AtLevel::enter(Level::TOP);
    let mut check = bounds::Check::begin();
    let sup_snap = sup.snapshot();
    let sub_snap = sub.snapshot();
    if has_open_in_data(&sup_snap) || has_open_in_data(&sub_snap) {
        return false;
    }
    let (sup_snap, sub_snap) = if rigid_sub {
        let (mut ts, _) =
            Type::skolemize_quant_slice(&[&sup_snap, &sub_snap], Level::TOP);
        let sub_s = ts.pop().unwrap();
        let sup_s = ts.pop().unwrap();
        (sup_s, sub_s)
    } else {
        (sup_snap.skolemize_quant(Level::TOP).0, sub_snap)
    };
    sup_snap.check_contains(env, &sub_snap).and_then(|()| check.end(env)).is_ok()
}

fn admits_fn(env: &Env, expected_ft: &FnType, lb: &LambdaDef) -> bool {
    let _level = AtLevel::enter(Level::TOP);
    let mut check = bounds::Check::begin();
    let (expected, _) =
        Type::Fn(TypArc::new(expected_ft.clone())).snapshot().skolemize_quant(Level::TOP);
    let inst = lb.sig().instantiate(current_level());
    expected
        .check_contains(env, &Type::Fn(TypArc::new(inst)))
        .and_then(|()| check.end(env))
        .is_ok()
}

/// Flatten `src` through `TVar`, `App`, `Ref`, and `Set` into concrete head members.
/// Returns `true` if `Type::Any` is reached (meaning unconstrained).
fn peel_src_members(env: &Env, src: &Type, out: &mut Vec<Type>) -> bool {
    fn go(env: &Env, t: &Type, seen: &mut AHashSet<RefKey>, out: &mut Vec<Type>) -> bool {
        ensure_sufficient(|| match t {
            Type::Any => true,
            Type::Bottom
            | Type::Param(_)
            | Type::Rigid(_)
            | Type::Scheme(_)
            | Type::Local(_)
            | Type::Hole
            | Type::Bound(_) => false,
            Type::Settled(s) => go(env, &s.typ, seen, out),
            Type::TVar(tv) => tv.binding().is_some_and(|b| go(env, &b, seen, out)),
            Type::App(c, a) => app_filled(c, a).is_some_and(|f| go(env, &f, seen, out)),
            Type::Ref(tr) => {
                let Some(def) =
                    tr.def_key().or_else(|| tr.resolve_in(env).map(|r| r.def_key()))
                else {
                    return false;
                };
                let rk = (def, (*tr.params).as_ptr().addr());
                if !seen.insert(rk) {
                    return false;
                }
                let ok = t
                    .lookup_ref_with(env, false)
                    .ok()
                    .flatten()
                    .is_some_and(|exp| go(env, &exp, seen, out));
                seen.remove(&rk);
                ok
            }
            Type::Set(ts) => ts.iter().any(|m| go(env, m, seen, out)),
            other => {
                out.push(other.clone());
                false
            }
        })
    }
    go(env, src, &mut LPooled::take(), out)
}

fn combine_src(parts: &mut SmallVec<[Type; 2]>) -> Option<Cow<'static, Type>> {
    match parts.len() {
        0 => Some(Cow::Owned(Type::Bottom)),
        1 => Some(Cow::Owned(parts.pop().unwrap())),
        _ => Some(Cow::Owned(Type::Set(TypSlice::from_iter(parts.drain(..))))),
    }
}

fn src_array_elem(env: &Env, src: &Type) -> Option<Cow<'static, Type>> {
    let mut members: LPooled<Vec<Type>> = LPooled::take();
    if peel_src_members(env, src, &mut members) {
        return None;
    }
    let mut parts: SmallVec<[Type; 2]> = SmallVec::new();
    for m in members.iter() {
        match m {
            Type::Array(et) => parts.push((**et).clone()),
            Type::Primitive(p) if p.contains(Typ::Array) => return None,
            _ => (),
        }
    }
    combine_src(&mut parts)
}

fn src_list_elem(env: &Env, src: &Type) -> Option<Cow<'static, Type>> {
    let mut members: LPooled<Vec<Type>> = LPooled::take();
    if peel_src_members(env, src, &mut members) {
        return None;
    }
    let mut parts: SmallVec<[Type; 2]> = SmallVec::new();
    for m in members.iter() {
        if let Type::List(et) = m {
            parts.push((**et).clone());
        }
    }
    combine_src(&mut parts)
}

fn src_map_kv(
    env: &Env,
    src: &Type,
) -> (Option<Cow<'static, Type>>, Option<Cow<'static, Type>>) {
    let mut members: LPooled<Vec<Type>> = LPooled::take();
    if peel_src_members(env, src, &mut members) {
        return (None, None);
    }
    let mut ks: SmallVec<[Type; 2]> = SmallVec::new();
    let mut vs: SmallVec<[Type; 2]> = SmallVec::new();
    for m in members.iter() {
        match m {
            Type::Map(mt) => {
                ks.push(mt.key.clone());
                vs.push(mt.value.clone());
            }
            Type::Primitive(p) if p.contains(Typ::Map) => return (None, None),
            _ => (),
        }
    }
    (combine_src(&mut ks), combine_src(&mut vs))
}

fn src_error_inner(env: &Env, src: &Type) -> Option<Cow<'static, Type>> {
    let mut members: LPooled<Vec<Type>> = LPooled::take();
    if peel_src_members(env, src, &mut members) {
        return None;
    }
    let mut parts: SmallVec<[Type; 2]> = SmallVec::new();
    for m in members.iter() {
        match m {
            Type::Error(et) => parts.push((**et).clone()),
            Type::Primitive(p) if p.contains(Typ::Error) => return None,
            _ => (),
        }
    }
    combine_src(&mut parts)
}

fn src_tuple_elem(
    env: &Env,
    src: &Type,
    len: usize,
    idx: usize,
) -> Option<Cow<'static, Type>> {
    let mut members: LPooled<Vec<Type>> = LPooled::take();
    if peel_src_members(env, src, &mut members) {
        return None;
    }
    let mut parts: SmallVec<[Type; 2]> = SmallVec::new();
    for m in members.iter() {
        if let Type::Tuple(ts) = m
            && ts.len() == len
        {
            parts.push(ts[idx].clone());
        }
    }
    combine_src(&mut parts)
}

fn src_struct_field(env: &Env, src: &Type, field: &ArcStr) -> Option<Cow<'static, Type>> {
    let mut members: LPooled<Vec<Type>> = LPooled::take();
    if peel_src_members(env, src, &mut members) {
        return None;
    }
    let mut parts: SmallVec<[Type; 2]> = SmallVec::new();
    for m in members.iter() {
        if let Type::Struct(fs) = m
            && let Some((_, ft, _)) = fs.iter().find(|(n, _, _)| n == field)
        {
            parts.push(ft.clone());
        }
    }
    combine_src(&mut parts)
}

fn src_variant_elem(
    env: &Env,
    src: &Type,
    tag: &ArcStr,
    len: usize,
    idx: usize,
) -> Option<Cow<'static, Type>> {
    let mut members: LPooled<Vec<Type>> = LPooled::take();
    if peel_src_members(env, src, &mut members) {
        return None;
    }
    let mut parts: SmallVec<[Type; 2]> = SmallVec::new();
    for m in members.iter() {
        if let Type::Variant(stag, ts, _) = m
            && stag == tag
            && ts.len() == len
        {
            parts.push(ts[idx].clone());
        }
    }
    combine_src(&mut parts)
}

fn src_permits_byref(env: &Env, target: &Type, src: &Type, rigid_sub: bool) -> bool {
    let mut members: LPooled<Vec<Type>> = LPooled::take();
    if peel_src_members(env, src, &mut members) {
        return true;
    }
    let mut any = false;
    for m in members.iter() {
        if matches!(m, Type::ByRef(..)) {
            any = true;
            if !types_subtyped_strict(env, target, m, rigid_sub) {
                return false;
            }
        }
    }
    any
}

fn src_permits_rust_abstract(
    env: &Env,
    target: &Type,
    id: AbstractId,
    src: &Type,
) -> bool {
    let mut members: LPooled<Vec<Type>> = LPooled::take();
    if peel_src_members(env, src, &mut members) {
        return false;
    }
    let mut any = false;
    for m in members.iter() {
        if matches!(m, Type::Abstract { id: mid, .. } if *mid == id) {
            any = true;
            if !types_subtyped_strict(env, target, m, true) {
                return false;
            }
        }
    }
    any
}

fn admits_int(
    env: &Env,
    hist: &mut AdmitHist,
    target: &Type,
    v: &Value,
    src: Option<&Type>,
    src_id: u64,
) -> bool {
    ensure_sufficient(|| admits_inner(env, hist, target, v, src, src_id))
}

fn admits_inner(
    env: &Env,
    hist: &mut AdmitHist,
    target: &Type,
    v: &Value,
    src: Option<&Type>,
    src_id: u64,
) -> bool {
    match target {
        Type::Any => true,
        Type::Bottom
        | Type::Param(_)
        | Type::Rigid(_)
        | Type::Scheme(_)
        | Type::Local(_)
        | Type::Hole
        | Type::Bound(_) => false,
        Type::Settled(s) => admits_int(env, hist, &s.typ, v, src, src_id),
        Type::TVar(tv) => {
            tv.binding().is_some_and(|t| admits_int(env, hist, &t, v, src, src_id))
        }
        Type::App(c, a) => {
            app_filled(c, a).is_some_and(|t| admits_int(env, hist, &t, v, src, src_id))
        }
        Type::Ref(tr) => {
            let def = tr.def_key().or_else(|| tr.resolve_in(env).map(|r| r.def_key()));
            let Some(def) = def else { return false };
            let rk = (def, (*tr.params).as_ptr().addr());
            let t = match hist.expanded.get(&rk) {
                Some((_, t)) => t.clone(),
                None => {
                    let t = target.lookup_ref_with(env, false).ok().flatten();
                    hist.expanded.insert(rk, (tr.params.clone(), t.clone()));
                    t
                }
            };
            let Some(t) = t else { return false };
            let key = (rk, (v as *const Value).addr(), src_id);
            match hist.met.entry(key) {
                Entry::Occupied(e) => match *e.get() {
                    Met::Decided(r) => return r,
                    Met::OnPath => {
                        hist.cuts += 1;
                        return false;
                    }
                },
                Entry::Vacant(e) => {
                    e.insert(Met::OnPath);
                }
            }
            let cuts = hist.cuts;
            let r = admits_int(env, hist, &t, v, src, src_id);
            match hist.cuts == cuts {
                true => hist.met.insert(key, Met::Decided(r)),
                false => hist.met.remove(&key),
            };
            r
        }
        Type::Primitive(p) => rep::kind(v).is_none() && p.contains(Typ::get(v)),
        Type::Array(et) if matches!(&**et, Type::Any) => rep::array_elems(v).is_some(),
        Type::Array(et) => match rep::array_elems(v) {
            Some(a) => {
                let elem_src = src.and_then(|s| src_array_elem(env, s));
                let child_id = hist.next_src(elem_src.is_some());
                a.iter()
                    .all(|e| admits_int(env, hist, et, e, elem_src.as_deref(), child_id))
            }
            None => false,
        },
        Type::List(et) if matches!(&**et, Type::Any) => list::is_list(v),
        Type::List(et) => {
            let elem_src = src.and_then(|s| src_list_elem(env, s));
            let child_id = hist.next_src(elem_src.is_some());
            let mut cur = v;
            loop {
                if list::is_nil(cur) {
                    break true;
                }
                match list::split(cur) {
                    Some((h, t)) => {
                        if !admits_int(env, hist, et, h, elem_src.as_deref(), child_id) {
                            break false;
                        }
                        cur = t;
                    }
                    None => break false,
                }
            }
        }
        Type::Map(m) if matches!(m.key, Type::Any) && matches!(m.value, Type::Any) => {
            matches!(v, Value::Map(_))
        }
        Type::Map(mt) => match v {
            Value::Map(m) => {
                let (k_src, v_src) = match src {
                    Some(s) => src_map_kv(env, s),
                    None => (None, None),
                };
                let k_id = hist.next_src(k_src.is_some());
                let v_id = hist.next_src(v_src.is_some());
                m.into_iter().all(|(k, val)| {
                    admits_int(env, hist, &mt.key, k, k_src.as_deref(), k_id)
                        && admits_int(env, hist, &mt.value, val, v_src.as_deref(), v_id)
                })
            }
            _ => false,
        },
        Type::Error(e) => match v {
            Value::Error(inner) => {
                let err_src = src.and_then(|s| src_error_inner(env, s));
                let child_id = hist.next_src(err_src.is_some());
                admits_int(env, hist, e, inner, err_src.as_deref(), child_id)
            }
            _ => false,
        },
        Type::Tuple(ts) => match rep::tuple_elems(v) {
            Some(elts) if elts.len() == ts.len() => {
                ts.iter().zip(elts.iter()).enumerate().all(|(i, (t, elem))| {
                    let elem_src = src.and_then(|s| src_tuple_elem(env, s, ts.len(), i));
                    let child_id = hist.next_src(elem_src.is_some());
                    admits_int(env, hist, t, elem, elem_src.as_deref(), child_id)
                })
            }
            _ => false,
        },
        Type::Struct(fs) => match rep::struct_fields(v) {
            Some(elts) if elts.len() == fs.len() => {
                fs.iter().zip(elts.iter()).all(|((n, t, _), fv)| match rep::field(fv) {
                    Some((key, val)) if n == key => {
                        let f_src = src.and_then(|s| src_struct_field(env, s, n));
                        let child_id = hist.next_src(f_src.is_some());
                        admits_int(env, hist, t, val, f_src.as_deref(), child_id)
                    }
                    _ => false,
                })
            }
            _ => false,
        },
        Type::Variant(tag, ts, _) => match rep::variant(v) {
            Some((t, payload)) if t == tag && payload.len() == ts.len() => {
                ts.iter().zip(payload.iter()).enumerate().all(|(i, (et, elem))| {
                    let elem_src =
                        src.and_then(|s| src_variant_elem(env, s, tag, ts.len(), i));
                    let child_id = hist.next_src(elem_src.is_some());
                    admits_int(env, hist, et, elem, elem_src.as_deref(), child_id)
                })
            }
            _ => false,
        },
        Type::Set(ts) => ts.iter().any(|t| admits_int(env, hist, t, v, src, src_id)),
        Type::Abstract { id, params } => match v {
            Value::Abstract(a) => match a.downcast_ref::<GxAbstract>() {
                Some(g) => {
                    g.id == *id
                        && g.params.len() == params.len()
                        && (params.is_empty()
                            || types_subtyped_strict(
                                env,
                                target,
                                &Type::Abstract { id: g.id, params: g.params.clone() },
                                true,
                            ))
                }
                None => {
                    !env.abstract_reps.contains_key(id)
                        && a.id().as_u64_pair().1 == id.inner()
                        && (params.is_empty()
                            || src.is_some_and(|st| {
                                src_permits_rust_abstract(env, target, *id, st)
                            }))
                }
            },
            _ => false,
        },
        Type::Fn(expected_ft) => match v.downcast_ref::<LambdaDef>() {
            Some(lb) => admits_fn(env, expected_ft, lb),
            None => false,
        },
        Type::ByRef(expected_mut, _) => {
            let Some((actual_mut, actual_inner)) = reference::ref_type(v) else {
                return false;
            };
            let actual = Type::ByRef(actual_mut, TypArc::new(actual_inner.clone()));
            let rigid_sub = matches!(expected_mut, Mutability::Mut);
            if !types_subtyped_strict(env, target, &actual, rigid_sub) {
                return false;
            }
            if let Some(st) = src
                && !src_permits_byref(env, target, st, rigid_sub)
            {
                return false;
            }
            true
        }
    }
}

/// Whether the untyped external value `v` (optionally statically typed as `src_typ`,
/// e.g. from a debugger expression) is soundly admitted into a runtime slot of type
/// `target`.
pub(super) fn admits_type(
    env: &Env,
    target: &Type,
    v: &Value,
    src_typ: Option<&Type>,
) -> bool {
    let mut hist = AdmitHist::default();
    let src_id = hist.next_src(src_typ.is_some());
    admits_int(env, &mut hist, target, v, src_typ, src_id)
}

#[cfg(test)]
#[path = "admit_test.rs"]
mod test;
