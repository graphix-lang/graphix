use super::{
    PRINTING_CELLS, ShortName, TVar, generated,
    task::{ChainEnds, CopyMemo, Forwards, Lowered},
};
use crate::{
    TypArc,
    env::Env,
    stack::ensure_sufficient,
    typ::{
        CoreTrait, FnType, PRINT_FLAGS, PinnedNodeMap, PinnedNodeSet, PrintFlag,
        RigidRef, SchemeRef, Type, rigid::QuantVar, setops::written_identical,
    },
};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cell::{Cell, RefCell},
    fmt, mem,
    ops::ControlFlow,
};
use triomphe::Arc;

/// A by-name substitution: the map, every name its types hold, read once,
/// when a quantified function type first asks, and the copy of each shared
/// composite, made once.
pub(in crate::typ) struct Subst<'a> {
    pub(super) known: &'a AHashMap<ArcStr, Type>,
    held: Option<LPooled<AHashSet<ArcStr>>>,
    ends: ChainEnds,
    pub(super) built: PinnedNodeMap<Option<Type>>,
    pub(super) bindings: u32,
    lowered: Option<Lowered>,
}

impl Forwards for Subst<'_> {
    fn ends(&mut self) -> &mut ChainEnds {
        &mut self.ends
    }

    fn lowered(&mut self) -> &mut Lowered {
        self.lowered.get_or_insert_with(Lowered::new)
    }

    fn in_binding(&mut self, entered: bool) {
        match entered {
            true => self.bindings += 1,
            false => self.bindings -= 1,
        }
    }
}

impl<'a> Subst<'a> {
    pub(in crate::typ) fn new(known: &'a AHashMap<ArcStr, Type>) -> Self {
        Self {
            known,
            held: None,
            ends: ChainEnds::default(),
            built: PinnedNodeMap::new(),
            bindings: 0,
            lowered: None,
        }
    }

    fn held(&mut self) -> &AHashSet<ArcStr> {
        let known = self.known;
        self.held.get_or_insert_with(|| {
            let mut held: LPooled<AHashSet<ArcStr>> = LPooled::take();
            let mut seen = PinnedNodeSet::new();
            for t in known.values() {
                t.names_held(&mut held, &mut seen)
            }
            held
        })
    }
}

/// The cells of `ft`'s quantifiers `names`, where a position names them
/// (a nested function type quantifying a name hides it), else as
/// [`FnType::each_quantifier`] finds them.
fn quantifier_vars(ft: &FnType, names: &[ArcStr], out: &mut AHashMap<ArcStr, QuantVar>) {
    fn go(
        t: &Type,
        names: &[ArcStr],
        hidden: &mut SmallVec<[ArcStr; 4]>,
        out: &mut AHashMap<ArcStr, QuantVar>,
        seen: &mut PinnedNodeSet,
    ) -> ControlFlow<()> {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                if names.contains(&tv.name) && !hidden.contains(&tv.name) {
                    out.entry(tv.name.clone())
                        .or_insert_with(|| QuantVar::Cell(tv.clone()));
                }
                match out.len() == names.len() {
                    true => ControlFlow::Break(()),
                    false => ControlFlow::Continue(()),
                }
            }
            Type::Scheme(sr) => {
                if names.contains(&sr.name) && !hidden.contains(&sr.name) {
                    out.entry(sr.name.clone())
                        .or_insert_with(|| QuantVar::Scheme(sr.clone()));
                }
                match out.len() == names.len() {
                    true => ControlFlow::Break(()),
                    false => ControlFlow::Continue(()),
                }
            }
            t if !seen.visit_part(t) => ControlFlow::Continue(()),
            Type::Fn(ft) => {
                let depth = hidden.len();
                hidden.extend(ft.quantifiers.iter().cloned());
                let r = ft.try_for_each_type(&mut |c| go(c, names, hidden, out, seen));
                hidden.truncate(depth);
                r
            }
            t => t.try_for_each_child(&mut |c| go(c, names, hidden, out, seen)),
        })
    }
    if names.is_empty() {
        return;
    }
    let mut seen = PinnedNodeSet::new();
    let _ =
        ft.try_for_each_type(&mut |t| go(t, names, &mut SmallVec::new(), out, &mut seen));
    if out.len() < names.len() {
        ft.each_quantifier_var(|q, qv| {
            if names.contains(q) {
                out.entry(q.clone()).or_insert_with(|| qv.clone());
            }
        })
    }
}

/// A by-name substitution `s` as it reads under the function type `ft`:
/// `ft`'s quantifiers shadow the names it gives, and each one a type
/// substituted under `ft` holds is renamed, to a name nothing there holds,
/// through a copy of its cell that `fresh` and the map give; with the
/// renames, `(old, new)`. `None` when `s` reads as it is.
pub(super) fn under_quantifiers(
    ft: &FnType,
    s: &mut Subst,
    fresh: &mut AHashMap<usize, TVar>,
) -> Option<(LPooled<AHashMap<ArcStr, Type>>, SmallVec<[(ArcStr, ArcStr); 2]>)> {
    let known = s.known;
    if ft.quantifiers.is_empty() || known.is_empty() {
        return None;
    }
    let bound = |n: &ArcStr| ft.quantifiers.contains(n);
    let shadowed = ft.quantifiers.iter().any(|q| known.contains_key(q));
    if !shadowed && !ft.quantifiers.iter().any(|q| s.held().contains(q)) {
        return None;
    }
    let mut avoid: LPooled<AHashSet<ArcStr>> = LPooled::take();
    avoid.extend(ft.quantifiers.iter().cloned());
    let mut seen = PinnedNodeSet::new();
    ft.for_each_type(&mut |t| t.names_held(&mut avoid, &mut seen));
    for (_, b) in ft.bounds.iter() {
        b.names_held(&mut avoid, &mut seen);
    }
    let mut held: LPooled<AHashSet<ArcStr>> = LPooled::take();
    seen.clear();
    for (n, t) in known.iter() {
        if avoid.contains(n) && !bound(n) {
            t.names_held(&mut held, &mut seen)
        }
    }
    let captured: SmallVec<[ArcStr; 2]> =
        ft.quantifiers.iter().filter(|q| held.contains(*q)).cloned().collect();
    if captured.is_empty() && !shadowed {
        return None;
    }
    let mut inner: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
    inner.extend(
        known.iter().filter(|(n, _)| !bound(n)).map(|(n, t)| (n.clone(), t.clone())),
    );
    avoid.extend(held.drain());
    let mut vars: LPooled<AHashMap<ArcStr, QuantVar>> = LPooled::take();
    quantifier_vars(ft, &captured, &mut vars);
    let mut renames: SmallVec<[(ArcStr, ArcStr); 2]> = SmallVec::new();
    let mut copies: SmallVec<[(QuantVar, TVar); 2]> = SmallVec::new();
    for q in captured {
        let name = name_apart(&q, |n| avoid.contains(n));
        avoid.insert(name.clone());
        match vars.get(&q) {
            Some(qv @ QuantVar::Cell(tv)) => {
                let copy = match fresh.get(&tv.cell_addr()) {
                    Some(f) => f.renamed(name.clone()),
                    None => {
                        let f = tv.fresh_copy().renamed(name.clone());
                        fresh.insert(tv.cell_addr(), f.clone());
                        copies.push((qv.clone(), f.clone()));
                        f
                    }
                };
                inner.insert(q.clone(), Type::TVar(copy));
            }
            Some(qv @ QuantVar::Scheme(sr)) => {
                let copy = match fresh.get(&sr.slot_addr()) {
                    Some(f) => f.renamed(name.clone()),
                    None => {
                        let f = TVar::empty_generic(name.clone());
                        fresh.insert(sr.slot_addr(), f.clone());
                        copies.push((qv.clone(), f.clone()));
                        f
                    }
                };
                inner.insert(q.clone(), Type::TVar(copy));
            }
            None => {
                inner.insert(q.clone(), Type::Param(name.clone()));
            }
        }
        renames.push((q, name));
    }
    let mut scoped = Subst::new(&inner);
    for (qv, copy) in copies {
        match qv {
            QuantVar::Cell(tv) => {
                tv.copy_into(&copy, fresh, &mut scoped, |t, f, s| {
                    t.replace_tvars_int(s, f)
                });
            }
            QuantVar::Scheme(sr) => {
                let declared: SmallVec<[Type; 1]> = sr
                    .declared()
                    .iter()
                    .map(|b| {
                        b.replace_tvars_int(&mut scoped, fresh)
                            .unwrap_or_else(|| b.clone())
                    })
                    .collect();
                let upper: SmallVec<[Type; 1]> = sr
                    .upper()
                    .iter()
                    .map(|b| {
                        b.replace_tvars_int(&mut scoped, fresh)
                            .unwrap_or_else(|| b.clone())
                    })
                    .collect();
                let lower: SmallVec<[Type; 1]> = sr
                    .lower()
                    .iter()
                    .map(|l| {
                        l.replace_tvars_int(&mut scoped, fresh)
                            .unwrap_or_else(|| l.clone())
                    })
                    .collect();
                copy.write_cell(|c| {
                    c.above.set(declared, upper);
                    c.lower = lower;
                });
            }
        }
    }
    Some((inner, renames))
}

/// `q` numbered to a name not `taken`.
fn name_apart(q: &str, taken: impl Fn(&ArcStr) -> bool) -> ArcStr {
    (1u64..)
        .map(|i| ArcStr::from(format_compact!("{q}{i}").as_str()))
        .find(|n| !taken(n))
        .unwrap()
}

/// `copy`, a walk's image of `ft` that inlined bindings, with each of
/// `ft`'s quantifiers renamed apart where a cell of its name that an
/// inlined binding brought would stand for it by name, as
/// [`under_quantifiers`] renames one a substituted type holds; where the
/// quantifier's image stands in no position (it is held through a bound),
/// the cells that would stand for it are renamed instead. `image` is the
/// walk's image of a cell of `ft`, `None` where it keeps the cell.
pub(in crate::typ) fn keep_quantifiers(
    ft: &FnType,
    mut copy: FnType,
    mut image: impl FnMut(&TVar) -> Option<Type>,
) -> FnType {
    if ft.quantifiers.is_empty() {
        return copy;
    }
    let mut own: SmallVec<[(ArcStr, TVar); 2]> = SmallVec::new();
    ft.each_quantifier(|q, tv| own.push((q.clone(), tv.clone())));
    let mut picked: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    copy.collect_tvars(&mut picked);
    for (q, tv) in own {
        let addr = match &image(&tv) {
            None => tv.cell_addr(),
            Some(Type::TVar(img)) => img.cell_addr(),
            Some(_) => continue,
        };
        if picked.get(&q).is_none_or(|p| p.cell_addr() == addr) {
            continue;
        }
        let mut avoid: LPooled<AHashSet<ArcStr>> = LPooled::take();
        let mut seen = PinnedNodeSet::new();
        copy.for_each_type(&mut |t| t.names_held(&mut avoid, &mut seen));
        avoid.extend(copy.quantifiers.iter().cloned());
        let name = name_apart(&q, |n| avoid.contains(n));
        let rename = |copy: &FnType, pick: &dyn Fn(&TVar) -> bool| {
            let mut memo = CopyMemo::default();
            copy.cow_walk(|t| t.renamed_cells(pick, &name, &mut memo))
        };
        copy = match rename(&copy, &|c| c.cell_addr() == addr) {
            Some(mut renamed) => {
                renamed.quantifiers = Arc::from_iter(
                    copy.quantifiers
                        .iter()
                        .map(|n| if *n == q { name.clone() } else { n.clone() }),
                );
                renamed
            }
            None => {
                rename(&copy, &|c| c.name == q && c.cell_addr() != addr).unwrap_or(copy)
            }
        };
    }
    copy
}

thread_local! {
    static PRINT_DEPTH: Cell<u32> = const { Cell::new(0) };
    static MESSAGE_DEPTH: Cell<u32> = const { Cell::new(0) };
    static SHOWN: RefCell<Shown> = RefCell::new(Shown::default());
    /// The cells of the [`HeldQuantifiers`] being printed.
    pub(super) static HELD: RefCell<SmallVec<[usize; 4]>> = RefCell::new(SmallVec::new());
    /// The variables of the definitions whose bodies this thread checks.
    pub(super) static DECLARED: RefCell<Declared> = RefCell::new(Declared::default());
}

/// A variable declared by a definition whose body is being checked (or a
/// hover-resolved quantifier), stored in [`Declared`] so formatting reserves
/// its name before numbering other cells apart.
#[derive(Debug, Clone)]
pub(super) enum DeclaredVar {
    Rigid(RigidRef, Option<TVar>),
    TVar(TVar),
}

impl DeclaredVar {
    fn name(&self) -> &ArcStr {
        match self {
            Self::Rigid(r, _) => r.name(),
            Self::TVar(tv) => &tv.name,
        }
    }

    fn unwritten(&self) -> bool {
        match self {
            Self::Rigid(r, _) => r.unwritten(),
            Self::TVar(tv) => tv.unwritten(),
        }
    }

    fn generated(&self) -> bool {
        match self {
            Self::Rigid(r, _) => r.generated(),
            Self::TVar(tv) => tv.generated(),
        }
    }

    fn addr(&self) -> Option<usize> {
        match self {
            Self::Rigid(r, _) => Some(r.slot_addr()),
            Self::TVar(tv) => tv.open_cell().map(|c| c.cell_addr()),
        }
    }

    fn own_addr(&self) -> usize {
        match self {
            Self::Rigid(r, _) => r.slot_addr(),
            Self::TVar(tv) => tv.cell_addr(),
        }
    }

    fn alias_addrs(&self) -> SmallVec<[usize; 2]> {
        let mut out = SmallVec::new();
        if let Self::Rigid(_, Some(tv)) = self {
            out.push(tv.cell_addr());
            if let Some(end) = tv.open_cell()
                && end.cell_addr() != tv.cell_addr()
            {
                out.push(end.cell_addr());
            }
        }
        out
    }
}

/// The variables the definitions whose bodies a thread checks declare,
/// innermost first, so diagnostics reserve their names in [`Shown`].
#[derive(Debug, Clone, Default)]
pub(crate) struct Declared(pub(super) Option<Arc<DeclaredFrame>>);

#[derive(Debug)]
pub(super) struct DeclaredFrame {
    vars: SmallVec<[DeclaredVar; 2]>,
    outer: Declared,
}

impl Declared {
    /// The variables of the definitions whose bodies this thread checks.
    pub(crate) fn current() -> Self {
        DECLARED.with_borrow(Self::clone)
    }

    /// `f`, naming the cells these variables declare by their names.
    pub(crate) fn printing<R>(&self, f: impl FnOnce() -> R) -> R {
        let _declared = Declaring::replace(self.clone());
        f()
    }

    /// Each variable of these, innermost frame first.
    fn for_each(&self, mut f: impl FnMut(&DeclaredVar)) {
        let Some(mut frame) = self.0.as_deref() else { return };
        loop {
            for v in frame.vars.iter() {
                f(v)
            }
            match frame.outer.0.as_deref() {
                Some(outer) => frame = outer,
                None => return,
            }
        }
    }
}

/// The variables a definition whose body this thread checks declares
/// ([`Declared`]) until this drops, which restores the enclosing ones.
#[must_use]
#[doc(hidden)]
pub struct Declaring(Declared);

impl Declaring {
    #[doc(hidden)]
    pub fn enter(vars: impl IntoIterator<Item = RigidRef>) -> Self {
        let vars: SmallVec<[DeclaredVar; 2]> =
            vars.into_iter().map(|r| DeclaredVar::Rigid(r, None)).collect();
        let outer = Declared::current();
        match vars.is_empty() {
            true => Self(outer),
            false => {
                Self::replace(Declared(Some(Arc::new(DeclaredFrame { vars, outer }))))
            }
        }
    }

    #[doc(hidden)]
    pub fn enter_with_tvars(vars: impl IntoIterator<Item = (RigidRef, TVar)>) -> Self {
        let vars: SmallVec<[DeclaredVar; 2]> =
            vars.into_iter().map(|(r, tv)| DeclaredVar::Rigid(r, Some(tv))).collect();
        let outer = Declared::current();
        match vars.is_empty() {
            true => Self(outer),
            false => {
                Self::replace(Declared(Some(Arc::new(DeclaredFrame { vars, outer }))))
            }
        }
    }

    fn replace(declared: Declared) -> Self {
        Self(DECLARED.replace(declared))
    }
}

impl Drop for Declaring {
    fn drop(&mut self) {
        DECLARED.set(mem::take(&mut self.0))
    }
}

/// What a refusal formatted after its check prints by as it stood when the
/// refusal was made: the quantifiers of its types no call picked (a
/// definition's own, read in its body, a `let rec`'s self-read, and one
/// instance's), which print where they occur though the definition's close
/// generalizes them, and the variables of the definitions being checked
/// ([`Declared`]), whose gates have closed by then. A type a tool shows
/// after the check holds the quantifiers of the definitions whose text it
/// is shown in ([`Self::resolving`]).
#[derive(Debug)]
pub struct HeldQuantifiers {
    held: SmallVec<[TVar; 2]>,
    declared: Declared,
}

impl HeldQuantifiers {
    pub(crate) fn of(types: [&Type; 2]) -> Self {
        let mut held = SmallVec::new();
        for t in types {
            t.each_quantifier(&mut |_, tv| {
                if let Some(c) = tv.open_cell()
                    && !c.level().is_generic()
                {
                    held.push(c)
                }
            })
        }
        Self { held, declared: Declared::current() }
    }

    /// `typ` resolved ([`Type::resolve_tvars`]), and what it prints by: the
    /// copies of the open cells of `held` it holds, each named by the name
    /// its handle in `held` carries when that is a declared name.
    pub fn resolving(typ: &Type, held: &[TVar]) -> (Type, Self) {
        let (typ, held) = typ.resolve_tvars_copying(held);
        let vars: SmallVec<[DeclaredVar; 2]> = held
            .iter()
            .filter(|c| !c.name.starts_with('_'))
            .cloned()
            .map(DeclaredVar::TVar)
            .collect();
        let declared = match vars.is_empty() {
            true => Declared::default(),
            false => Declared(Some(Arc::new(DeclaredFrame {
                vars,
                outer: Declared::default(),
            }))),
        };
        (typ, Self { held, declared })
    }

    /// The copies of the held cells the resolved type holds.
    pub fn cells(&self) -> &[TVar] {
        &self.held
    }

    /// `f`, printing as the types stood where they were made.
    pub fn printing<R>(&self, f: impl FnOnce() -> R) -> R {
        struct Truncate(usize);
        impl Drop for Truncate {
            fn drop(&mut self) {
                HELD.with_borrow_mut(|h| h.truncate(self.0))
            }
        }
        self.declared.printing(|| {
            if self.held.is_empty() {
                return f();
            }
            let _truncate = Truncate(HELD.with_borrow_mut(|h| {
                let len = h.len();
                h.extend(self.held.iter().map(TVar::cell_addr));
                len
            }));
            f()
        })
    }
}

/// The names one message gave its named cells where cells print as they
/// stand ([`crate::print_standing`]), from its outermost
/// [`crate::format_with_flags`] to that one's end ([`Message`]): a cell a
/// printing signature's header lists until that signature ends
/// ([`quantifiers_apart`]), any other until the message does
/// ([`printed_name`]).
#[derive(Default)]
struct Shown {
    names: AHashMap<usize, ArcStr>,
    /// The cells the message printed as what they hold ([`prints_held`]).
    held: AHashSet<usize>,
    /// The names of `names`, each one cell's.
    taken: AHashSet<ArcStr>,
    /// The name a declared variable's open cell printed under, by the
    /// cell's end: each handle a copy made of it prints under that one.
    declared: AHashMap<usize, ArcStr>,
    /// Every name the message showed a cell under, and every name a type
    /// it printed holds once `unwalked` is walked: a name numbered apart
    /// is none of them.
    used: AHashSet<ArcStr>,
    /// The types the message printed whose names `used` lacks.
    unwalked: SmallVec<[Type; 2]>,
    /// Whether the active [`Declared`] variables have reserved their names
    /// for their own cells in this message.
    reserved: bool,
    /// Counter for per-message numbering of generated cells (`_1`, `_2`, ...).
    gen_next: u32,
    /// Whether any table or counter has been written since the last clear.
    dirty: bool,
}

impl Shown {
    /// The capacity the tables keep from one message to the next.
    const KEPT: usize = 64;

    fn show(&mut self, addr: usize, name: ArcStr) {
        self.dirty = true;
        self.taken.insert(name.clone());
        self.used.insert(name.clone());
        self.names.insert(addr, name);
    }

    /// Reserve the names of [`Declared::current()`] for their own cells so
    /// a callee's copy numbers apart rather than the program's own variable.
    /// Under `StandingHeaders` alone (hover), only variables actually reached
    /// by `top` reserve their names so unrelated generic types keep theirs.
    fn reserve_declared(&mut self, top: &Type) {
        if self.reserved {
            return;
        }
        let deref = PRINT_FLAGS.get().contains(PrintFlag::DerefTVars);
        DECLARED.with_borrow(|d| {
            if d.0.is_none() {
                return;
            }
            self.reserved = true;
            self.dirty = true;
            let mut vars: SmallVec<[(DeclaredVar, usize); 4]> = SmallVec::new();
            d.for_each(|v| {
                if v.unwritten() || v.generated() {
                    return;
                }
                let Some(end) = v.addr() else { return };
                if deref
                    || top.reaches_cell(end)
                    || v.alias_addrs().iter().any(|&a| top.reaches_cell(a))
                {
                    vars.push((v.clone(), end));
                }
            });
            for (v, _) in &vars {
                self.used.insert(v.name().clone());
            }
            for (v, end) in vars {
                let name = match self.declared.get(&end) {
                    Some(name) => name.clone(),
                    None => {
                        let name = self.free_name(v.name());
                        self.declared.insert(end, name.clone());
                        self.show(end, name.clone());
                        name
                    }
                };
                self.show(v.own_addr(), name.clone());
                for alias in v.alias_addrs() {
                    self.declared.insert(alias, name.clone());
                    self.show(alias, name.clone());
                }
            }
        });
    }

    fn hide(&mut self, addr: usize) {
        if let Some(name) = self.names.remove(&addr) {
            self.taken.remove(&name);
        }
    }

    /// Next per-message generated name (`_1`, `_2`, ...), skipping any taken.
    fn next_generated(&mut self) -> ArcStr {
        self.dirty = true;
        loop {
            self.gen_next += 1;
            let name = ArcStr::from(format_compact!("_{}", self.gen_next).as_str());
            if !self.taken.contains(&name) && !self.used.contains(&name) {
                return name;
            }
        }
    }

    /// `name` unless a cell prints under it, then numbered apart.
    fn free_name(&mut self, name: &ArcStr) -> ArcStr {
        match self.taken.contains(name) {
            false => name.clone(),
            true => self.numbered_apart(name),
        }
    }

    /// `name` numbered apart from every name the message uses; a
    /// generated name as its short form, `_` and a number, which no
    /// generated name prints as.
    fn numbered_apart(&mut self, name: &ArcStr) -> ArcStr {
        let mut seen = PinnedNodeSet::new();
        for t in self.unwalked.drain(..) {
            t.names_held(&mut self.used, &mut seen)
        }
        let taken = |n: &ArcStr| self.used.contains(n);
        match generated(name) {
            false => name_apart(name, taken),
            true => name_apart(&format_compact!("{}_", ShortName(name)), taken),
        }
    }

    fn clear(&mut self) {
        if !self.dirty {
            return;
        }
        if self.names.capacity() > Self::KEPT
            || self.held.capacity() > Self::KEPT
            || self.used.capacity() > Self::KEPT
            || self.declared.capacity() > Self::KEPT
            || self.unwalked.capacity() > Self::KEPT
        {
            *self = Self::default()
        } else {
            self.names.clear();
            self.held.clear();
            self.taken.clear();
            self.declared.clear();
            self.used.clear();
            self.unwalked.clear();
            self.reserved = false;
            self.gen_next = 0;
            self.dirty = false;
        }
    }
}

/// A message being formatted ([`crate::format_with_flags`]). Until the
/// outermost one ends, each named cell its types show that no header
/// lists keeps one name ([`printed_name`]).
pub(crate) struct Message;

impl Message {
    pub(crate) fn enter() -> Self {
        MESSAGE_DEPTH.set(MESSAGE_DEPTH.get() + 1);
        Message
    }
}

impl Drop for Message {
    fn drop(&mut self) {
        let depth = MESSAGE_DEPTH.get() - 1;
        MESSAGE_DEPTH.set(depth);
        if depth == 0 && PRINT_DEPTH.get() == 0 {
            SHOWN.with_borrow_mut(|s| s.clear())
        }
    }
}

/// A type being printed: keeps generated variable names numbered `_1`,
/// `_2`, ... across the printed type (or enclosing [`Message`]), and under
/// [`crate::print_standing`] reserves declared names for their own cells.
pub(in crate::typ) struct Printing;

impl Printing {
    /// `top` is the type being printed where no print encloses this one,
    /// evaluated only under [`crate::print_standing`].
    pub(in crate::typ) fn enter(top: impl FnOnce() -> Type) -> Self {
        let depth = PRINT_DEPTH.get();
        if depth == 0 && crate::print_standing() {
            let top = top();
            SHOWN.with_borrow_mut(|s| {
                s.reserve_declared(&top);
                s.unwalked.push(top);
                s.dirty = true;
            })
        }
        PRINT_DEPTH.set(depth + 1);
        Printing
    }
}

impl Drop for Printing {
    fn drop(&mut self) {
        let depth = PRINT_DEPTH.get() - 1;
        PRINT_DEPTH.set(depth);
        if depth == 0 && MESSAGE_DEPTH.get() == 0 {
            SHOWN.with_borrow_mut(|s| s.clear())
        }
    }
}

/// The refusal note of a definition's declared variable needing bounds its
/// signature does not declare, formatted lazily inside the enclosing
/// refusal's message so cell names agree across the whole message.
pub(in crate::typ) struct UndeclaredBound {
    var: RigidRef,
    own: SmallVec<[Type; 2]>,
    needs: SmallVec<[Type; 2]>,
    /// What does the work without the bound, where something does.
    instead: &'static str,
}

impl UndeclaredBound {
    pub(in crate::typ) fn new(var: &RigidRef, env: &Env, needs: &[&Type]) -> Self {
        let own: SmallVec<[Type; 2]> = var
            .bounds()
            .iter()
            .filter(|own| {
                !matches!(own, Type::Any)
                    && !needs.iter().any(|c| c.implies(env, own).unwrap_or(false))
            })
            .cloned()
            .collect();
        let prints = |c: &&Type| {
            matches!(c, Type::Ref(r)
                if env.trait_of_ref(r) == Some(CoreTrait::Display.id()))
        };
        let instead = match needs.iter().any(prints) {
            true => ", or write `\"[..]\"`, which prints any value",
            false => "",
        };
        let needs = needs.iter().map(|c| (*c).clone()).collect();
        Self { var: var.clone(), own, needs, instead }
    }
}

impl fmt::Display for UndeclaredBound {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let raw_name = self.var.name().clone();
        let mut written_part = |t: &Type| {
            t.written_form_with(&mut |_| None, &mut |r| {
                (!crate::is_lowered(r.name())).then(|| Type::Param(r.name().clone()))
            })
        };
        let own_written: SmallVec<[Option<Type>; 2]> =
            self.own.iter().map(&mut written_part).collect();
        let needs_written: SmallVec<[Option<Type>; 2]> =
            self.needs.iter().map(&mut written_part).collect();
        let writable = own_written.iter().chain(&needs_written).all(Option::is_some);
        let fmt_written = |t: &Type| {
            let _flags =
                crate::Restore::replace(&PRINT_FLAGS, PrintFlag::ReplacePrims.into());
            format_compact!("{t}")
        };
        let fmt_fallback = |t: &Type| {
            crate::format_with_flags(
                PrintFlag::DerefTVars | PrintFlag::ReplacePrims,
                || format_compact!("{t}"),
            )
        };
        let mut within = CompactString::default();
        for (i, (orig, w)) in self.needs.iter().zip(&needs_written).enumerate() {
            if i > 0 {
                within.push_str(" + ");
            }
            let part = match w {
                Some(w) => fmt_written(w),
                None => fmt_fallback(orig),
            };
            within.push_str(&part);
        }
        let mut bound = CompactString::default();
        if writable {
            for w in own_written.iter().flatten() {
                bound.push_str(&fmt_written(w));
                bound.push_str(" + ");
            }
            bound.push_str(&within);
        }
        if crate::is_lowered(&raw_name) {
            let param = raw_name.strip_prefix('#').unwrap_or(&raw_name);
            write!(
                f,
                "the body needs `{param}` within {within}, which the signature does not \
                 declare"
            )?;
            if writable {
                let mut avoid: LPooled<AHashSet<ArcStr>> = LPooled::take();
                DECLARED.with_borrow(|d| {
                    d.for_each(|v| {
                        if !v.unwritten() {
                            avoid.insert(v.name().clone());
                        }
                    })
                });
                let mut seen = PinnedNodeSet::new();
                for t in own_written.iter().chain(&needs_written).flatten() {
                    t.names_held(&mut avoid, &mut seen);
                }
                let a = arcstr::literal!("a");
                let var = match avoid.contains(&a) {
                    false => a,
                    true => name_apart("a", |n| avoid.contains(n)),
                };
                write!(f, ": write '{var}: {bound} |{param}: '{var}|")?;
            }
            return f.write_str(self.instead);
        }
        let shown = match crate::print_standing() {
            true => {
                let _printing = Printing::enter(|| Type::Rigid(self.var.clone()));
                printed_rigid_name(&self.var)
            }
            false => raw_name,
        };
        write!(
            f,
            "the body needs '{} within {within}, which the signature does not declare",
            ShortName(&shown)
        )?;
        if writable {
            write!(f, ": write '{}: {bound}", ShortName(&shown))?;
        }
        f.write_str(self.instead)
    }
}

fn printed_var_name(
    addr: usize,
    raw_name: &ArcStr,
    is_generated: bool,
    is_unwritten: bool,
    declared_key: impl FnOnce() -> usize,
) -> ArcStr {
    let standing = crate::print_standing();
    if !standing && !is_generated {
        return raw_name.clone();
    }
    if PRINT_DEPTH.get() == 0 && MESSAGE_DEPTH.get() == 0 {
        return match is_generated {
            true => arcstr::literal!("_1"),
            false => raw_name.clone(),
        };
    }
    SHOWN.with_borrow_mut(|s| match s.names.get(&addr) {
        Some(name) => name.clone(),
        None if is_unwritten => raw_name.clone(),
        None => {
            let name = if !standing {
                s.next_generated()
            } else {
                let end = declared_key();
                match s.declared.get(&end) {
                    Some(name) => name.clone(),
                    None => match is_generated {
                        true => s.next_generated(),
                        false => s.free_name(raw_name),
                    },
                }
            };
            s.show(addr, name.clone());
            name
        }
    })
}

pub(in crate::typ) fn printed_rigid_name(r: &RigidRef) -> ArcStr {
    let addr = r.slot_addr();
    printed_var_name(addr, r.name(), r.generated(), r.unwritten(), || addr)
}

pub(in crate::typ) fn printed_scheme_name(sr: &SchemeRef) -> ArcStr {
    let addr = sr.slot_addr();
    printed_var_name(addr, sr.name(), sr.generated(), sr.unwritten(), || addr)
}

pub(in crate::typ) fn fmt_scheme(
    sr: &SchemeRef,
    f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
    if !PRINT_FLAGS.get().contains(PrintFlag::DerefTVars) {
        if sr.name().as_str() == "self" {
            return write!(f, "self");
        }
        if sr.name().starts_with('#') {
            let cons = sr.bounds();
            if let [c] = &cons[..] {
                return write!(f, "{c}");
            }
        }
        write!(f, "'{}", ShortName(&printed_scheme_name(sr)))
    } else {
        let _printing = Printing::enter(|| Type::Scheme(sr.clone()));
        let addr = sr.slot_addr();
        if !PRINTING_CELLS.with_borrow_mut(|s| s.insert(addr)) {
            return write!(f, "'{}: …", ShortName(&printed_scheme_name(sr)));
        }
        let res = (|| {
            let cons = sr.bounds();
            let below = sr.lower();
            let held = !below.is_empty() && sr.generated();
            if held {
                match &below[..] {
                    [l] => return write!(f, "{l}"),
                    many => {
                        write!(f, "[")?;
                        for (i, l) in many.iter().enumerate() {
                            write!(f, "{}{l}", if i == 0 { "" } else { ", " })?;
                        }
                        return write!(f, "]");
                    }
                }
            }
            let name = printed_scheme_name(sr);
            if crate::is_lowered(&name) && below.is_empty() && !cons.is_empty() {
                for (n, c) in cons.iter().enumerate() {
                    write!(f, "{}{c}", if n == 0 { "" } else { " + " })?;
                }
                return Ok(());
            }
            write!(f, "'{}: unbound", ShortName(&name))?;
            let once = cons
                .iter()
                .enumerate()
                .filter(|(i, c)| !cons[..*i].iter().any(|p| written_identical(p, c)));
            for (n, (_, c)) in once.enumerate() {
                write!(f, "{}{c}", if n == 0 { " within " } else { " & " })?;
            }
            for (i, t) in below.iter().enumerate() {
                write!(f, "{}{t}", if i == 0 { " above " } else { " | " })?;
            }
            Ok(())
        })();
        PRINTING_CELLS.with_borrow_mut(|s| s.remove(&addr));
        res
    }
}

pub(in crate::typ) fn fmt_rigid(r: &RigidRef, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    if !PRINT_FLAGS.get().contains(PrintFlag::DerefTVars) {
        if r.name().as_str() == "self" {
            return write!(f, "self");
        }
        if r.name().starts_with('#') {
            let cons = r.bounds();
            if let [c] = &cons[..] {
                return write!(f, "{c}");
            }
        }
        write!(f, "'{}", ShortName(&printed_rigid_name(r)))
    } else {
        let _printing = Printing::enter(|| Type::Rigid(r.clone()));
        let addr = r.slot_addr();
        if !PRINTING_CELLS.with_borrow_mut(|s| s.insert(addr)) {
            return write!(f, "'{}: …", ShortName(&printed_rigid_name(r)));
        }
        let res = (|| {
            let cons = r.bounds();
            let below = r.lower();
            let name = printed_rigid_name(r);
            if crate::is_lowered(&name) && below.is_empty() && !cons.is_empty() {
                for (n, c) in cons.iter().enumerate() {
                    write!(f, "{}{c}", if n == 0 { "" } else { " + " })?;
                }
                return Ok(());
            }
            write!(f, "'{}: unbound", ShortName(&name))?;
            let once = cons
                .iter()
                .enumerate()
                .filter(|(i, c)| !cons[..*i].iter().any(|p| written_identical(p, c)));
            for (n, (_, c)) in once.enumerate() {
                write!(f, "{}{c}", if n == 0 { " within " } else { " & " })?;
            }
            for (i, t) in below.iter().enumerate() {
                write!(f, "{}{t}", if i == 0 { " above " } else { " | " })?;
            }
            Ok(())
        })();
        PRINTING_CELLS.with_borrow_mut(|s| s.remove(&addr));
        res
    }
}

/// The name `tv` prints under where cells print as they stand
/// ([`crate::print_standing`]), else its own: the one a printing signature
/// gave the cell its header lists ([`quantifiers_apart`]), and for any
/// other named cell, its own unless the message being printed showed another
/// cell under it, then numbered apart, so two instances' cells of one
/// declared or inferred variable read as two.
pub(in crate::typ) fn printed_name(tv: &TVar) -> ArcStr {
    printed_var_name(tv.cell_addr(), &tv.name, tv.generated(), tv.unwritten(), || {
        tv.stands_for()
    })
}

/// Whether `tv`, whose cell holds a binding or lower bounds, prints as
/// what it holds rather than under a name: a generated variable does.
/// Where cells print as they stand ([`crate::print_standing`]) the first
/// handle of a cell the message prints decides for every other, so a
/// cell that a copy named after a callee's variable ([`TVar::named_as`])
/// never prints both bare and under that name.
pub(super) fn prints_held(tv: &TVar) -> bool {
    if !crate::print_standing() || PRINT_DEPTH.get() == 0 {
        return tv.generated();
    }
    let addr = tv.cell_addr();
    SHOWN.with_borrow_mut(|s| {
        if s.held.contains(&addr) {
            return true;
        }
        if s.names.contains_key(&addr) {
            return false;
        }
        let held = tv.generated();
        if held {
            s.dirty = true;
            s.held.insert(addr);
        }
        held
    })
}

/// The cells a printing signature's header lists, hidden as it ends.
struct Listed(LPooled<Vec<usize>>);

impl Drop for Listed {
    fn drop(&mut self) {
        SHOWN.with_borrow_mut(|s| self.0.drain(..).for_each(|addr| s.hide(addr)))
    }
}

/// `f`, printing `ft`, with each quantifier `ft`'s header lists
/// ([`TVar::heads_a_printed_signature`]) printing under a name apart from
/// the other cells of its name `ft` holds and from every name the message
/// being printed shows another cell under, where cells print as they
/// stand ([`crate::print_standing`]).
pub(in crate::typ) fn quantifiers_apart<R>(ft: &FnType, f: impl FnOnce() -> R) -> R {
    let _printing = Printing::enter(|| Type::Fn(TypArc::new(ft.clone())));
    if !crate::print_standing() || ft.quantifiers.is_empty() {
        return f();
    }
    let mut own: SmallVec<[(ArcStr, usize); 2]> = SmallVec::new();
    ft.each_quantifier_var(|q, v| match v {
        QuantVar::Cell(tv) => {
            if tv.heads_a_printed_signature() {
                own.push((q.clone(), tv.cell_addr()));
            }
        }
        QuantVar::Scheme(sr) => {
            let held = HELD.with_borrow(|h| h.contains(&sr.slot_addr()));
            if !held {
                own.push((q.clone(), sr.slot_addr()));
            }
        }
    });
    if own.is_empty() {
        return f();
    }
    let mut listed = Listed(LPooled::take());
    for (q, addr) in own {
        let mut seen = PinnedNodeSet::new();
        let alone = ft
            .try_for_each_type(&mut |t| t.holds_other_cell(&q, addr, &mut seen))
            .is_continue();
        SHOWN.with_borrow_mut(|s| {
            if s.names.contains_key(&addr) {
                return;
            }
            let name = if generated(&q) {
                s.next_generated()
            } else if alone && !s.taken.contains(&q) {
                q
            } else {
                s.numbered_apart(&q)
            };
            s.show(addr, name);
            listed.0.push(addr)
        })
    }
    f()
}
