use crate::{
    GcSlice, PrintFlag,
    env::Env,
    expr::{AbstractOf, Apart, ManyMembers, Origin, StructurePattern},
    format_with_flags,
    node::Holders,
    stack::ensure_sufficient,
    typ::{TVar, Type},
};
use ahash::AHashMap;
use anyhow::anyhow;
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;

/// What holds a pattern: what its refusals call it and how they write
/// its annotation.
#[derive(Clone, Copy)]
pub(in crate::node) enum Holder {
    Arm,
    Let,
    Formal,
}

/// `t` as a hint writes it: each open cell by the binding whose type it
/// is, else by the name it was written with, else numbered.
pub(in crate::node) fn written_named(holders: &mut Holders, t: &Type) -> Option<Type> {
    t.written_form(&mut |tv| match tv.is_bound() {
        true => None,
        false => holders
            .name_cell(tv)
            .or_else(|| tv.written_open())
            .or_else(|| Holders::waits(tv).then(|| holders.number(tv))),
    })
}

/// A [`ManyMembers`] refusal of a part of `whole`, the pattern
/// `holder` holds, told with the bindings whose types the undecided cells
/// are, a cell no binding names numbered.
pub(in crate::node) fn members_refusal(
    env: &Env,
    e: anyhow::Error,
    at: &Origin,
    holder: Holder,
    whole: &StructurePattern,
) -> anyhow::Error {
    let Some(u) = e.downcast_ref::<ManyMembers>() else { return e };
    let mut holders = Holders::new(env, None);
    let mut written = |t: &Type| written_named(&mut holders, t);
    let [a, b] = &u.members;
    let (a, b, meanings) = match (written(a), written(b)) {
        (Some(a), Some(b)) => {
            (format_compact!("{a}"), format_compact!("{b}"), holders.meanings(at))
        }
        _ => format_with_flags(PrintFlag::DerefTVars, || {
            (format_compact!("{a}"), format_compact!("{b}"), CompactString::new(""))
        }),
    };
    let pat = &u.pattern;
    let site = match holder {
        Holder::Arm => "select",
        Holder::Let => "let",
        Holder::Formal => "parameter",
    };
    match u.apart {
        Apart::Undecided => {
            let fix = match holder {
                Holder::Arm => {
                    format_compact!("the member you mean, e.g. `T as {whole}`")
                }
                Holder::Let => format_compact!(
                    "the binding with the type it binds, `let {whole}: T = ..`"
                ),
                Holder::Formal => {
                    format_compact!("the parameter with the type it binds, `{whole}: T`")
                }
            };
            anyhow!(
                "the pattern {pat} matches two members, {a} and {b}, told apart by types \
                 not decided at this {site}; annotate those types, or {fix}, or name \
                 every field{meanings}"
            )
        }
        Apart::Decided => {
            let share_fields = match &u.members {
                [Type::Struct(x), Type::Struct(y)] => {
                    x.len() == y.len()
                        && x.iter().zip(y.iter()).all(|((m, _, _), (n, _, _))| m == n)
                }
                _ => false,
            };
            let fix = match (holder, share_fields) {
                (Holder::Arm, _) => {
                    format_compact!("annotate the member you mean, e.g. `T as {whole}`")
                }
                (_, true) => format_compact!(
                    "name every field of {pat}, which the members share, or take the \
                     value apart in a select, `T as {whole}`"
                ),
                (_, false) => format_compact!(
                    "the members do not share their fields: bind the value whole and \
                     take it apart in a select, `T as {whole}`"
                ),
            };
            anyhow!(
                "the pattern {pat} matches more than one member, {a} and {b}; {fix}\
                 {meanings}"
            )
        }
    }
}

/// The refusal of `pat`, over a value of `typ`, testing or binding inside
/// a value of `tv`, a type variable its definition holds rigid
/// ([`StructurePattern::meets_rigid`]), told as the type to write.
pub(in crate::node) fn rigid_refusal(
    env: &Env,
    ids: &AbstractOf,
    pat: &StructurePattern,
    typ: &Type,
    tv: &TVar,
    holder: Holder,
) -> anyhow::Error {
    let var = Var::of(tv);
    let bounds = tv.typed_bounds(env);
    let what = match (var.what(), &bounds[..]) {
        (Some(what), _) => what,
        (None, [b]) => format_compact!(
            "a value of a type variable of the definition bounded by {b}, which types \
             none of its parts"
        ),
        (None, _) => format_compact!(
            "a value of a type variable of the definition, which types none of its \
             parts"
        ),
    };
    let alone = is_alone(typ, tv);
    if alone
        && let Some(b) =
            bounds.iter().find(|b| !pat.may_hold(env, ids, b).unwrap_or(true))
    {
        let what = format_compact!(
            "{pat} matches no value of {}, whose bound is {b}",
            var.label()
        );
        return match holder {
            Holder::Arm => anyhow!("unreachable arm: {what}, unused match cases"),
            Holder::Let | Holder::Formal => anyhow!("{what}"),
        };
    }
    if let Holder::Arm = holder
        && in_abstract_param(env, typ, tv)
    {
        let test = match &bounds[..] {
            [b] => format_compact!("`{b} as ..`"),
            _ => format_compact!("`T as ..`"),
        };
        return anyhow!(
            "{pat} tests inside {what}; an abstract type's parameter holds the variable, \
             and a type test of the abstract matches only the parameters it writes: bind \
             the payload by a name and test that, {test}, or {}",
            var.replaced("its bound")
        );
    }
    let written = rigid_written(env, ids, pat, typ, tv);
    let mut named: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    if let Some(t) = &written {
        t.collect_tvars(&mut named);
    }
    let in_test = |c: &TVar| written.is_none() || named.contains_key(&c.name);
    if let Some(c) = unbounded_in_bounds(env, tv, &in_test) {
        let (head, fix) = match holder {
            Holder::Arm => (
                format_compact!("{pat} tests inside {what}"),
                format_compact!("write the type it tests, `T as {pat}`"),
            ),
            Holder::Let => (
                format_compact!("the pattern {pat} binds inside {what}"),
                format_compact!(
                    "annotate the binding with the type it binds, `let {pat}: T = ..`"
                ),
            ),
            Holder::Formal => (
                format_compact!("the parameter {pat} binds inside {what}"),
                format_compact!("annotate it with the type it binds, `{pat}: T`"),
            ),
        };
        return anyhow!(
            "{head}: the bound of {} holds {c}, which no type bounds; bound {c} by one, \
             `{c}: T`, then {fix}",
            var.label()
        );
    }
    let or_bound = var.or_bound(tv);
    match (holder, written) {
        (Holder::Arm, Some(t)) if t.holds_fn(env) => anyhow!(
            "{pat} tests inside {what}, and no type test holds its function type: \
             {}",
            var.replaced("its bound")
        ),
        (Holder::Arm, Some(t)) => {
            anyhow!("{pat} tests inside {what}: write the type it tests, `{t} as {pat}`")
        }
        (Holder::Arm, None)
            if alone
                && bounds.is_empty()
                && let Some(how) = var.bounding(tv, "tests") =>
        {
            anyhow!("{pat} tests inside {what}: {how}, and write that type, `T as {pat}`")
        }
        (Holder::Arm, None) => anyhow!(
            "{pat} tests inside {what}: write the type it tests, `T as {pat}`{or_bound}"
        ),
        (Holder::Let, _) if in_abstract_param(env, typ, tv) => anyhow!(
            "the pattern {pat} binds inside {what}; an abstract type's parameter holds \
             the variable, which no annotation widens: {}",
            var.replaced("the type it binds")
        ),
        (Holder::Let, Some(t)) => anyhow!(
            "the pattern {pat} binds inside {what}: annotate the binding, `let {pat}: \
             {t} = ..`"
        ),
        (Holder::Let, None)
            if alone
                && bounds.is_empty()
                && let Some(how) = var.bounding(tv, "binds") =>
        {
            anyhow!(
                "the pattern {pat} binds inside {what}: {how}, and annotate the binding \
                 with it, `let {pat}: T = ..`"
            )
        }
        (Holder::Let, None) => anyhow!(
            "the pattern {pat} binds inside {what}: annotate the binding with the type \
             it binds, `let {pat}: T = ..`{or_bound}"
        ),
        (Holder::Formal, Some(t)) => anyhow!(
            "the parameter {pat} binds inside {what}: annotate it with the type it \
             binds, `{pat}: {t}`"
        ),
        (Holder::Formal, None) => anyhow!(
            "the parameter {pat} binds inside {what}: annotate it with the type it \
             binds, `{pat}: T`"
        ),
    }
}

/// How a refusal tells a type variable its definition holds rigid: by what
/// the program wrote for it.
enum Var {
    /// A variable the program declared, `'a`.
    Written(CompactString),
    /// A trait in argument position, `|s: Show|`.
    Trait(CompactString),
    /// The receiver of a trait default, `self`.
    Receiver,
    /// A variable no signature being checked names.
    Unnamed,
}

impl Var {
    /// `tv`, a variable a definition being checked holds rigid, as the
    /// program wrote it ([`TVar::declared_name`]): a pattern meets the
    /// variable at whatever handle a merge left, which the checker may have
    /// made up or a callee declared.
    fn of(tv: &TVar) -> Self {
        match tv.declared_name() {
            None => Self::Unnamed,
            Some(n) if &*n == "self" => Self::Receiver,
            Some(n) if n.starts_with('#') => match &tv.cell_above()[..] {
                [c] => Self::Trait(format_compact!("{c}")),
                _ => Self::Unnamed,
            },
            Some(n) => Self::Written(format_compact!("'{n}")),
        }
    }

    /// The value a pattern tests or binds inside.
    fn holder(&self) -> CompactString {
        match self {
            Self::Written(v) => {
                format_compact!("a value of {v}, a type variable of the definition")
            }
            Self::Trait(t) => format_compact!("a value of the trait {t}"),
            Self::Receiver => format_compact!("a value of self"),
            Self::Unnamed => {
                format_compact!(
                    "a value of the variable, a type variable of the definition"
                )
            }
        }
    }

    /// [`Self::holder`] and that no type test types any part of it; `None`
    /// where no signature names the variable.
    fn what(&self) -> Option<CompactString> {
        match self {
            Self::Unnamed => None,
            _ => {
                Some(format_compact!("{}, which types none of its parts", self.holder()))
            }
        }
    }

    /// The variable as a message names it.
    fn label(&self) -> CompactString {
        match self {
            Self::Written(v) => v.clone(),
            Self::Trait(t) => format_compact!("the trait {t}"),
            Self::Receiver => format_compact!("self"),
            Self::Unnamed => format_compact!("the variable"),
        }
    }

    /// How to write `what` in place of the variable.
    fn replaced(&self, what: &str) -> CompactString {
        match self {
            Self::Written(_) | Self::Unnamed => {
                format_compact!(
                    "declare no {}, writing {what} in its place",
                    self.label()
                )
            }
            Self::Trait(t) => format_compact!(
                "declare no parameter of the trait {t}, writing a type in its place"
            ),
            Self::Receiver => format_compact!("write the type in place of self"),
        }
    }

    /// How to give `tv` the type a pattern `verb`s (tests or binds) as its
    /// bound, in place of the bound it has, as the whole of what to write
    /// for it; `None` where the program writes no declaration of it.
    fn bounding(&self, tv: &TVar, verb: &str) -> Option<CompactString> {
        match self {
            Self::Written(v) => {
                let cs = tv.cell_above();
                let how = match &cs[..] {
                    [] => format_compact!("bound {v} by the type it {verb}"),
                    [c] => format_compact!(
                        "replace the bound of {v}, {c}, by the type it {verb}"
                    ),
                    _ => {
                        format_compact!("replace the bounds of {v} by the type it {verb}")
                    }
                };
                Some(format_compact!("{how}, `{v}: T`"))
            }
            Self::Trait(_) => Some(format_compact!(
                "declare the parameter as a named variable bounded by the type it \
                 {verb}, `'a: T`"
            )),
            Self::Receiver | Self::Unnamed => None,
        }
    }

    /// The tail of a remedy that writes the type: ", or ..." where the
    /// variable has no bound a program wrote yet.
    fn or_bound(&self, tv: &TVar) -> CompactString {
        match self {
            Self::Written(v) if tv.cell_above().is_empty() => {
                format_compact!(", or bound {v}")
            }
            Self::Trait(_) => format_compact!(
                ", or declare the parameter as a named variable bounded by the type it \
                 tests, `'a: T`"
            ),
            _ => CompactString::default(),
        }
    }
}

/// Whether `typ` is the variable `tv` itself.
fn is_alone(typ: &Type, tv: &TVar) -> bool {
    matches!(typ, Type::TVar(t) if t.open_cell().is_some_and(|c| c.same_cell(tv)))
}

/// Whether `c` is a variable a program wrote, held rigid with no bound of
/// its own: a test written over it cannot name it.
fn unbounded(env: &Env, c: &TVar) -> bool {
    c.is_rigid()
        && c.written_open().is_some()
        && c.typed_bounds(env).is_empty()
        && c.cell_above().is_empty()
}

/// A variable a bound of `tv` holds that is [`unbounded`] and `wanted`.
fn unbounded_in_bounds(
    env: &Env,
    tv: &TVar,
    wanted: &dyn Fn(&TVar) -> bool,
) -> Option<TVar> {
    tv.typed_bounds(env)
        .iter()
        .find_map(|b| b.first_open(&|c| unbounded(env, c) && wanted(c)))
}

/// Whether `typ` is a variable beside `null`, whose test fuses written over
/// the whole of it and not over the members a pattern may hold.
fn nullable_variable(env: &Env, typ: &Type) -> bool {
    let mut members: SmallVec<[Type; 8]> = SmallVec::new();
    typ.union_members_with(env, &mut members, &mut |_| ()).is_ok()
        && !members.is_empty()
        && members
            .iter()
            .all(|m| matches!(m, Type::Primitive(p) if *p == BitFlags::from(Typ::Null)))
}

/// The type `pat` tests written out: `typ` with `tv` at its one typed
/// bound. Where `typ` is the variable alone or the variable beside `null`,
/// only the members of that union `pat` may hold. `None` where `tv` has no one typed bound.
fn rigid_written(
    env: &Env,
    ids: &AbstractOf,
    pat: &StructurePattern,
    typ: &Type,
    tv: &TVar,
) -> Option<Type> {
    let bounds = tv.typed_bounds(env);
    let [bound] = &bounds[..] else { return None };
    let bound = rigid_as_bounds(env, bound)?;
    let is_tv = |t: &TVar| t.open_cell().is_some_and(|c| c.same_cell(tv));
    let t = typ.written_form(&mut |t| is_tv(t).then(|| bound.clone()))?;
    let t = slices_written(env, pat, &t)?;
    let mut members: SmallVec<[Type; 8]> = SmallVec::new();
    t.union_members(env, &mut members).ok()?;
    let held: SmallVec<[Type; 8]> = members
        .iter()
        .filter(|m| pat.may_hold(env, ids, m).unwrap_or(true))
        .cloned()
        .collect();
    if !is_alone(typ, tv)
        && nullable_variable(env, typ)
        && !held.iter().any(|m| is_abstract(env, m))
    {
        return Some(t);
    }
    let t = match &held[..] {
        [] => t,
        _ if held.len() == members.len() => t,
        [m] => m.clone(),
        _ => Type::Set(GcSlice::from_iter(held)),
    };
    Some(abstract_parts_held(env, ids, pat, &t))
}

/// `t` with each union, written or named, that a part of `pat` tests by
/// an abstract pattern narrowed to the members that part may hold: an
/// abstract pattern over a union is refused.
fn abstract_parts_held(
    env: &Env,
    ids: &AbstractOf,
    pat: &StructurePattern,
    t: &Type,
) -> Type {
    use StructurePattern as P;
    let parts = |ps: &[StructurePattern], ts: &[Type]| -> GcSlice<Type> {
        ps.iter()
            .zip(ts.iter())
            .map(|(p, t)| abstract_parts_held(env, ids, p, t))
            .collect()
    };
    ensure_sufficient(|| match (pat, t) {
        (P::Abstract { .. }, Type::Set(_) | Type::Ref(_)) => {
            let mut members: SmallVec<[Type; 8]> = SmallVec::new();
            if t.union_members(env, &mut members).is_err() {
                return t.clone();
            }
            let held: SmallVec<[Type; 8]> = members
                .into_iter()
                .filter(|m| pat.may_hold(env, ids, m).unwrap_or(true))
                .collect();
            match &held[..] {
                [m] => m.clone(),
                _ => t.clone(),
            }
        }
        (P::Tuple { binds, .. }, Type::Tuple(ts)) if binds.len() == ts.len() => {
            Type::Tuple(parts(binds, ts))
        }
        (P::Variant { tag, binds, .. }, Type::Variant(u, ts, at))
            if tag == u && binds.len() == ts.len() =>
        {
            Type::Variant(u.clone(), parts(binds, ts), *at)
        }
        (P::Struct { binds, .. }, Type::Struct(fs)) => Type::Struct(
            fs.iter()
                .map(|(n, ft, at)| {
                    let ft = match binds.iter().find(|(m, _, _)| m == n) {
                        Some((_, p, _)) => abstract_parts_held(env, ids, p, ft),
                        None => ft.clone(),
                    };
                    (n.clone(), ft, *at)
                })
                .collect(),
        ),
        _ => t.clone(),
    })
}

/// Whether `t` is an abstract type, written or named: an abstract
/// pattern over a union holding it is refused, so its test is the member.
fn is_abstract(env: &Env, t: &Type) -> bool {
    match t {
        Type::Abstract { .. } => true,
        Type::Ref(_) => {
            matches!(t.lookup_ref_probe(env), Some((_, Type::Abstract { .. })))
        }
        _ => false,
    }
}

/// `t`, the type a test over `pat` writes, with each application of an
/// open constructor (`'c<T>`) a slice of `pat` stands over written as the
/// slice's collection ([`StructurePattern::collection_view`]); `None` where
/// one is left, which no test can write.
fn slices_written(env: &Env, pat: &StructurePattern, t: &Type) -> Option<Type> {
    fn holds_app(t: &Type) -> bool {
        ensure_sufficient(|| match t {
            Type::App(..) => true,
            t => {
                let mut found = false;
                t.for_each_child(&mut |c| found = found || holds_app(c));
                found
            }
        })
    }
    let t = pat.collection_view(env, t).unwrap_or_else(|| t.clone());
    (!holds_app(&t)).then_some(t)
}

/// Whether `t` holds `tv` in an abstract type's parameter, which no
/// annotation widens.
fn in_abstract_param(env: &Env, t: &Type, tv: &TVar) -> bool {
    fn holds(t: &Type, tv: &TVar) -> bool {
        ensure_sufficient(|| match t.deref_cloned() {
            None => is_alone(t, tv),
            Some(t) => {
                let mut found = false;
                t.for_each_child(&mut |c| found = found || holds(c, tv));
                found
            }
        })
    }
    ensure_sufficient(|| {
        let t = match t {
            Type::Ref(_) => match t.lookup_ref_probe(env) {
                Some((_, a @ Type::Abstract { .. })) => Some(a),
                _ => Some(t.clone()),
            },
            t => t.deref_cloned(),
        };
        match t {
            None => false,
            Some(Type::Abstract { ref params, .. }) => {
                params.iter().any(|p| holds(p, tv))
            }
            Some(t) => {
                let mut found = false;
                t.for_each_child(&mut |c| found = found || in_abstract_param(env, c, tv));
                found
            }
        }
    })
}

/// `t` as a program writes it, each type variable a definition holds
/// rigid with one typed bound written as that bound, whose values a test
/// over a value of it meets.
fn rigid_as_bounds(env: &Env, t: &Type) -> Option<Type> {
    ensure_sufficient(|| {
        t.written_form(&mut |tv| {
            let c = tv.open_cell().filter(|c| c.is_rigid())?;
            match &c.typed_bounds(env)[..] {
                [b] => rigid_as_bounds(env, b),
                _ => None,
            }
        })
    })
}
