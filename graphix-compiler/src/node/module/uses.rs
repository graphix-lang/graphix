use crate::{
    CFlag, CompileCtx, Node, PendingImport, Scope,
    env::{
        ChangesLater, Env, Glob, ImportEntry, ListModule, OpenList, Redeclared,
        Unsettled, UseAnchor, UseSite, WaitingGlob, WaitingUse, scope_kind,
    },
    expr::{
        At, CatchRole, Decorations, Expr, ExprKind, ModPath, ModuleKind, Name, Origin,
        SeqKind, Sig, SigKind, UseItem, seq::SEQ_READS,
    },
    ide::ModuleRefSite,
    node::Nop,
    stack::ensure_sufficient,
    typ::Type,
};
use ahash::AHashMap;
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use netidx_core::path::Path;
use netidx_value::Value;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{fmt, iter};
use triomphe::Arc;

/// What one item of a `use` installs.
enum UseInstall {
    Glob(Glob),
    Import {
        key: CompactString,
        entry: ImportEntry,
    },
    /// Nothing: the prelude provides it.
    Nothing,
}

/// The glob the `use` item `item` installs at `scope`; `None` when it
/// is no glob.
pub(super) fn use_glob(
    env: &Env,
    scope: &ModPath,
    item: &UseItem,
) -> Result<Option<Glob>> {
    if !item.is_glob() {
        return Ok(None);
    }
    let parts: LPooled<Vec<&str>> = Path::parts(&*item.path.0).collect();
    let Some((_, prefix)) = parts.split_last() else { bail!("use: empty path") };
    Ok(Some(match env.use_anchor(scope, prefix)? {
        None => bail!("a glob needs a path prefix"),
        Some(UseAnchor::Chain(a)) => Glob::Chain(ModPath(Path::from(ArcStr::from(a)))),
        Some(UseAnchor::Module(m)) => Glob::Module(m),
    }))
}

/// Each module `e` declares at the level of the list it is a statement of:
/// the statement itself when it is a `mod`, and a dynamic module written
/// where a value is (`let st = mod foo dynamic { .. }`, a call's argument,
/// a dynamic module's source). What opens a scope of its own declares at
/// that scope's level, and is not entered.
fn declared_module_decls<'a>(e: &'a Expr, f: &mut impl FnMut(&'a Name, &'a ModuleKind)) {
    match &e.kind {
        ExprKind::Block { .. }
        | ExprKind::Lambda(_)
        | ExprKind::Trait(_)
        | ExprKind::Impl(_) => (),
        ExprKind::Select(s) => declared_module_decls(&s.arg, f),
        ExprKind::Catch(c) => {
            if let CatchRole::Machine { manual: Some(m), .. } = &c.role {
                declared_module_decls(m, f)
            }
        }
        ExprKind::Seq(s) => {
            if matches!(s.kind, SeqKind::Fresh)
                && let Some(t) = &s.trigger
            {
                declared_module_decls(t.expr(), f)
            }
        }
        ExprKind::SeqMachine(m) => declared_module_decls(&m.pc, f),
        ExprKind::SeqCapture(c) => {
            declared_module_decls(&c.snapshot, f);
            declared_module_decls(&c.live, f);
        }
        ExprKind::Module { name, value } => {
            f(name, value);
            if let ModuleKind::Dynamic { source, .. } = &**value {
                declared_module_decls(source, f)
            }
        }
        _ => ensure_sufficient(|| e.for_each_child(&mut |c| declared_module_decls(c, f))),
    }
}

pub(crate) fn declared_modules<'a>(e: &'a Expr, f: &mut impl FnMut(&'a Name)) {
    declared_module_decls(e, &mut |name, _| f(name))
}

/// Whether statement `e` of a list declares a module there: what
/// [`Unsettled`] records of it is no longer to come once it begins.
pub(crate) fn declares_module(e: &Expr) -> bool {
    let mut declares = false;
    declared_modules(e, &mut |_| declares = true);
    declares
}

/// The modules and traits a glob of the module `value` brings.
fn provided_modules(value: &ModuleKind) -> Option<SmallVec<[CompactString; 4]>> {
    let of_sig = |sig: &Sig| {
        let named = sig.items.iter().filter_map(|si| match &si.kind {
            SigKind::Module(m) => Some(m.as_str().into()),
            SigKind::Trait(t) => Some(t.name.as_str().into()),
            _ => None,
        });
        named.collect()
    };
    match value {
        ModuleKind::Unresolved { .. } => None,
        ModuleKind::Dynamic { sig, .. } | ModuleKind::Resolved { sig: Some(sig), .. } => {
            Some(of_sig(sig))
        }
        ModuleKind::Resolved { sig: None, exprs, .. } => {
            let mut names = SmallVec::new();
            for e in exprs.iter() {
                declared_modules(e, &mut |name| names.push(name.as_str().into()));
                if let ExprKind::Trait(t) = &e.kind {
                    names.push(t.name.as_str().into())
                }
            }
            Some(names)
        }
    }
}

/// The modules the statements `exprs` declare in their own list.
pub(crate) fn list_modules<'a>(
    exprs: impl Iterator<Item = &'a Expr>,
) -> SmallVec<[ListModule; 4]> {
    let mut modules = SmallVec::new();
    for (stmt, e) in exprs.enumerate() {
        declared_module_decls(e, &mut |name, value| {
            modules.push(ListModule {
                stmt,
                name: name.as_str().into(),
                provides: provided_modules(value),
            })
        });
    }
    modules
}

/// The segment of `item`'s path that is read at the level of its own list,
/// at `scope`, and how many follow it: the path's first, or the one below
/// the keywords and module names that lead to the level from outside.
fn level_segment<'a>(
    env: &Env,
    scope: &ModPath,
    item: &'a UseItem,
) -> Option<(&'a str, usize)> {
    let keyword = |s: &&str| matches!(*s, "self" | "super" | "package");
    let mut parts = Path::parts(&*item.path.0).peekable();
    let mut lead: SmallVec<[&str; 4]> = SmallVec::new();
    while let Some(k) = parts.next_if(keyword) {
        lead.push(k)
    }
    if !lead.is_empty() {
        let anchor = env.path_anchor(scope, &lead).ok()??;
        for own in Path::parts(&scope.0).skip(Path::levels(anchor)) {
            parts.next_if_eq(&own)?;
        }
    }
    let seg = parts.next().filter(|s| !keyword(s) && *s != "*")?;
    Some((seg, parts.count()))
}

/// The first names of `items`' paths ([`level_segment`]) that another `use`
/// of the list at `scope` may bring: not one the list declares or has
/// imported by name.
fn open_leads<'e, 'a: 'e>(
    env: &'e Env,
    scope: &'e ModPath,
    items: &'a [UseItem],
) -> impl Iterator<Item = &'a str> + use<'e, 'a> {
    items.iter().filter_map(move |item| {
        let (lead, _) = level_segment(env, scope, item)?;
        (!env.shadows_globs(scope, lead)).then_some(lead)
    })
}

/// A `use` of a statement list, or of an interface, not installed yet.
pub(crate) struct Waiting<'a> {
    pub(crate) stmt: usize,
    pub(super) pos: crate::SourcePosition,
    pub(super) ori: &'a Arc<Origin>,
    reexport: bool,
    items: &'a [UseItem],
    dec: Option<&'a Decorations>,
    /// Its path is read through what a declaration still to come may bring.
    changes_later: bool,
    /// Why, where that was found by reading the path.
    pub(super) refused: Option<anyhow::Error>,
}

pub(crate) type WaitingList<'a> = SmallVec<[Waiting<'a>; 8]>;

impl fmt::Display for Waiting<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let [first, rest @ ..] = self.items else { return f.write_str("use {}") };
        if rest.is_empty() {
            return write!(f, "use {first}");
        }
        write!(f, "use {{{first}")?;
        rest.iter().try_for_each(|item| write!(f, ", {item}"))?;
        f.write_str("}")
    }
}

impl<'a> Waiting<'a> {
    fn new(
        stmt: usize,
        pos: crate::SourcePosition,
        ori: &'a Arc<Origin>,
        reexport: bool,
        items: &'a [UseItem],
        dec: Option<&'a Decorations>,
    ) -> Self {
        let (changes_later, refused) = (false, None);
        Self { stmt, pos, ori, reexport, items, dec, changes_later, refused }
    }

    fn binds(&self, name: &str) -> bool {
        self.items.iter().any(|item| item.bound_name() == Some(name))
    }

    fn globs(&self) -> impl Iterator<Item = &'a UseItem> + use<'a> {
        self.items.iter().filter(|item| item.is_glob())
    }

    fn has_glob(&self) -> bool {
        self.globs().next().is_some()
    }

    fn compile(
        &self,
        env: &mut Env,
        pending: &mut Vec<PendingImport>,
        replace: bool,
        scope: &ModPath,
    ) -> Result<()> {
        let Self { pos, ori, reexport, items, .. } = *self;
        compile_use_items_at(env, pending, pos, ori, scope, replace, reexport, items)
    }

    /// Install it, where its paths name something.
    fn install(
        &mut self,
        env: &mut Env,
        pending: &mut Vec<PendingImport>,
        replace: bool,
        scope: &ModPath,
    ) -> Result<bool> {
        match self.compile(env, pending, replace, scope) {
            Ok(()) => {
                mark_read(env, scope, self.dec);
                Ok(true)
            }
            Err(e) if e.is::<Redeclared>() => Err(e).placed(self.ori, self.pos),
            Err(e) => {
                self.refused = e.is::<ChangesLater>().then_some(e);
                Ok(false)
            }
        }
    }
}

/// The `use`s of the interface `sig`.
pub(crate) fn sig_uses(sig: &Sig) -> WaitingList<'_> {
    let uses = sig.items.iter().enumerate().filter_map(|(i, si)| match &si.kind {
        SigKind::Use { reexport, names } => {
            Some(Waiting::new(i, si.pos, &si.ori, *reexport, names, None))
        }
        _ => None,
    });
    uses.collect()
}

/// Whether a `use` can be installed, as its list stands.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Held {
    No,
    /// A trait of the list still to compile is on its path.
    Trait,
    /// A glob read through a module still to compile may bring its first
    /// name.
    Later,
    /// The waiting `use` at this index brings its first name.
    By(usize),
}

/// Whether an item of a `use` brings a module of some name.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Brings {
    No,
    Yes,
    /// What it reads has still to compile.
    Later,
}

/// The waiting `use`s of the list at `scope`, as `env` stands.
struct Order<'e, 'a> {
    env: &'e Env,
    scope: &'e ModPath,
    waiting: &'e [Waiting<'a>],
    later_trait: &'e dyn Fn(&str) -> bool,
}

impl<'a> Order<'_, 'a> {
    fn leads(&self, i: usize) -> impl Iterator<Item = &'a str> {
        open_leads(self.env, self.scope, self.waiting[i].items)
    }

    fn others(&self, i: usize) -> impl Iterator<Item = (usize, &Waiting<'a>)> {
        self.waiting.iter().enumerate().filter(move |(j, _)| *j != i)
    }

    /// The segments `item` reads below a trait of the list still to
    /// compile, if it reads one.
    fn below_trait(&self, item: &UseItem) -> Option<usize> {
        level_segment(self.env, self.scope, item)
            .and_then(|(lead, below)| (self.later_trait)(lead).then_some(below))
    }

    fn brings(&self, item: &UseItem, name: &str) -> Brings {
        let Self { env, scope, .. } = self;
        let yes = |b| if b { Brings::Yes } else { Brings::No };
        let read = match item.bound_name() {
            Some(bound) if bound != name => return Brings::No,
            // `use m` alone leaves `m` the meaning it has without it
            Some(_) if level_segment(env, scope, item) == Some((name, 0)) => {
                return Brings::No;
            }
            _ if let Some(below) = self.below_trait(item) => {
                return yes(below == 0 && !item.is_glob());
            }
            Some(_) => env.resolve_module(scope, &item.path).map(|m| m.is_some()),
            None => use_glob(env, scope, item)
                .map(|g| g.is_some_and(|g| env.glob_brings_module(&g, name))),
        };
        match read {
            Ok(b) => yes(b),
            Err(e) if e.is::<ChangesLater>() => Brings::Later,
            Err(_) => Brings::No,
        }
    }

    /// The waiting `use` that binds a first name of `i`'s by name.
    fn named_by(&self, i: usize) -> Option<usize> {
        self.leads(i).find_map(|lead| {
            let binds =
                |item: &UseItem| !item.is_glob() && self.brings(item, lead) != Brings::No;
            self.others(i).find_map(|(j, o)| o.items.iter().any(binds).then_some(j))
        })
    }

    fn held(&self, i: usize) -> Held {
        let items = self.waiting[i].items;
        if items.iter().any(|item| self.below_trait(item).is_some()) {
            return Held::Trait;
        }
        if let Some(j) = self.named_by(i) {
            return Held::By(j);
        }
        let mut held = Held::No;
        for (j, other) in self.others(i) {
            if !other.has_glob() || self.named_by(j).is_some() {
                continue;
            }
            for lead in self.leads(i) {
                for glob in other.globs() {
                    match self.brings(glob, lead) {
                        Brings::Later => return Held::Later,
                        Brings::Yes => held = Held::By(j),
                        Brings::No => (),
                    }
                }
            }
        }
        held
    }

    /// Whether a path of `i` names no module, as yet or at all.
    fn unread(&self, i: usize) -> bool {
        self.waiting[i].items.iter().any(|item| {
            let parts: LPooled<Vec<&str>> = Path::parts(&*item.path.0).collect();
            match parts.split_last() {
                None => false,
                Some((_, [])) => !matches!(
                    self.env.resolve_module(self.scope, &item.path),
                    Ok(Some(_))
                ),
                Some((_, prefix)) => self.env.use_anchor(self.scope, prefix).is_err(),
            }
        })
    }
}

/// The refusal of `x`, whose first name `y` brings, where `y` can only be
/// read once `x` is.
fn each_waits(scope: &ModPath, x: &Waiting, y: &Waiting) -> anyhow::Error {
    anyhow!(
        "the first name of `{x}` is one `{y}` of this {kind} brings, and `{y}` is read \
         only after `{x}`: import what you need of one of the two by name, renamed \
         (`as`) where the other's path starts with that name",
        kind = scope_kind(scope)
    )
    .placed(x.ori, x.pos)
}

// XCR claude for claude: [bug/medium] This holds back a `use` whose
// first segment another waiting `use` binds by name, but not one whose
// first segment a waiting glob may bring. So `{ use sub::x; use a::*; x
// }` imports from the outer `sub` and `{ use a::*; use sub::x; x }`
// from `a::sub`: two imports that change places give values of two
// types, though a list's declarations hold throughout it. With two
// globs, `{ use sub::*; use a::*; x }` is refused as ambiguous between
// `/sub` and `/a/sub`. Install a list's globs first, each once no
// waiting `use` binds its own first segment, then the imports; a glob
// that leads through a name another glob brings needs the same care.
// Two globs must not wait for each other, so a waiting glob cannot
// simply count as binding every lead. probe:
// design/review-2026-12-26/repro/x-scoping-use-order-with-glob.sh
// (x-scoping-05)
// 2026-12-28 claude: After the fix of (x-scoping-01) this order is the
// only way left for a list's use to be read past a glob of the list: of
// every order of mod ui, use ui::* and use list::len (or list::*, or
// list as l), the ones with the use above the glob still take the
// package's list. A glob that itself waits is the same case: in mod ui;
// use ui::sub::*; use list::len, where ui::sub declares list, the glob
// is not installed when list is looked up. When globs go first, an
// import must wait for a waiting glob too. ListModule::provides
// (env/lexical.rs) says what a glob of a module not compiled yet
// brings, so use str::len need not wait for one that brings no str.
// 2026-12-28 claude: The waiting glob matters with every statement in
// its natural order too: in mod a; use a::*; use b::*; use list::len,
// where a declares b and b declares list, use b::* waits for a and list
// is read past it as the package's (it prints the package's answer, on
// every build). In a lambda, { use list::*; use us::*; len(x) } takes
// the package's list alone since (rev1228-05), where it was refused as
// ambiguous before. ~/ptmp/fix27/scratch/f/rv-xs01/gen.py makes random
// lists with an oracle for what each name means; what it still calls
// WRONG is this CR.
// 2026-12-28 claude: The rule: the first name of a use's path is what every
// reader of its list finds it to be, in any order. drain_uses (one routine for
// a statement list and an interface) installs a use once no other of the list
// may still bring that name, by name or by glob, a glob not read yet included;
// a path missed in a module still to compile now says so (Env::lookup_at). Uses
// that each bring the other's first name are refused, where the order decided.
// Fail without the fix:
// lang::modules::{the_uses_of_a_list_mean_the_same_in_any_order,
// the_uses_of_a_module_mean_the_same_in_any_order,
// uses_that_wait_for_each_other_are_refused,
// uses_that_wait_for_each_other_by_name_are_refused,
// a_glob_that_brings_the_name_it_was_reached_by_is_refused},
// node::writes::test::free_binds_matches_compiler_use_order_all_five_shapes.
// Not changed: the items of one use statement never see each other's names.

/// Install each `use` of `waiting` that can be: a path's first name is what
/// it is to every reader of the list, so a `use` is installed once no other
/// of the list may still bring that name. Where each of several may, those
/// go first that another waits for and nothing found so far holds; one that
/// then brings a name one of them has read is refused, and so are `use`s
/// that wait for each other. What stays in `waiting` names something still
/// to compile, or nothing.
pub(super) fn drain_uses(
    env: &mut Env,
    pending: &mut Vec<PendingImport>,
    replace: bool,
    scope: &ModPath,
    waiting: &mut WaitingList,
    later_trait: &dyn Fn(&str) -> bool,
) -> Result<()> {
    waiting.retain(|w| {
        !env.use_installed(scope, &UseSite { pos: w.pos, ori: w.ori.clone() })
    });
    // with the first names it read that another may still bring
    let mut guessed: SmallVec<[(Waiting, SmallVec<[&str; 2]>); 2]> = SmallVec::new();
    loop {
        let n = waiting.len();
        let order = Order { env, scope, waiting, later_trait };
        let held: SmallVec<[Held; 8]> = (0..n).map(|i| order.held(i)).collect();
        // whether nothing a `use` of which `brings_unknown` may bring is a
        // first name of `i`'s
        let open = |i: usize, brings_unknown: &dyn Fn(usize) -> bool| {
            held[i] == Held::No
                && !order.leads(i).any(|lead| {
                    order.others(i).any(|(j, o)| {
                        (o.has_glob() || o.binds(lead)) && brings_unknown(j)
                    })
                })
        };
        let moves = |j: usize| matches!(held[j], Held::By(_));
        // in this order: what no other can change; what another waits for;
        // what only a path that names nothing holds up
        let picks = |i: usize| {
            [
                open(i, &|j| moves(j) || order.unread(j)),
                held[i] == Held::No && held.contains(&Held::By(i)),
                open(i, &moves),
            ]
        };
        let ready: SmallVec<[[bool; 3]; 8]> = (0..n).map(picks).collect();
        let mut gone = 0;
        for pick in 0..3 {
            for i in (0..n).filter(|&i| ready[i][pick]) {
                let w = &mut waiting[i - gone];
                let now = Order { env, scope, waiting: &[], later_trait };
                let brings =
                    |lead| w.items.iter().any(|it| now.brings(it, lead) == Brings::Yes);
                let misread =
                    guessed.iter().find(|(_, leads)| leads.iter().copied().any(brings));
                if let Some((g, _)) = misread {
                    return Err(each_waits(scope, g, w));
                }
                let leads = open_leads(env, scope, w.items).collect();
                if !w.install(env, pending, replace, scope)? {
                    continue;
                }
                let w = waiting.remove(i - gone);
                gone += 1;
                if pick == 1 {
                    guessed.push((w, leads))
                }
            }
            if gone > 0 {
                break;
            }
        }
        if gone > 0 {
            continue;
        }
        for (i, w) in waiting.iter_mut().enumerate() {
            w.changes_later = match held[i] {
                Held::By(_) | Held::Trait => false,
                Held::Later => true,
                Held::No => !ready[i][2] || w.refused.is_some(),
            }
        }
        // the `use`s each waits for, one after the other
        let chain = |i: usize| {
            iter::successors(Some(i), |&at| match held[at] {
                Held::By(j) => Some(j),
                _ => None,
            })
        };
        let circular = (0..n).find(|&i| chain(i).nth(n).is_some());
        if let Some((i, j)) = circular.and_then(|i| Some((i, chain(i).nth(1)?))) {
            return Err(each_waits(scope, &waiting[i], &waiting[j]));
        }
        let settled = waiting.iter().all(|w| w.refused.is_none())
            && held.iter().all(|h| matches!(h, Held::No | Held::By(_)));
        // nothing to come brings what the last of a chain names
        if settled
            && let Some(i) = (0..n).find(|&i| moves(i))
            && let Some(w) = chain(i).last().map(|j| &waiting[j])
        {
            return w.compile(env, pending, replace, scope).placed(w.ori, w.pos);
        }
        return Ok(());
    }
}

/// `use` statements in a statement list that could not be installed when
/// the list opened because their path crosses a `mod` or `trait` the list
/// itself declares; retried after each such declaration compiles.
pub(crate) struct WaitingUses<'a> {
    waiting: WaitingList<'a>,
    modules: SmallVec<[&'a str; 8]>,
    traits: SmallVec<[(usize, &'a str); 4]>,
    settled_from: usize,
}

impl<'a> WaitingUses<'a> {
    pub(crate) fn is_waiting(&self, stmt: usize) -> bool {
        self.waiting.iter().any(|w| w.stmt == stmt)
    }

    /// Whether the list declares a module or a trait.
    pub(crate) fn brings(&self) -> bool {
        !self.modules.is_empty() || !self.traits.is_empty()
    }

    /// Each module and trait the list declares, `true` for a module.
    pub(crate) fn declared(&self) -> impl Iterator<Item = (&'a str, bool)> {
        let modules = self.modules.iter().map(|m| (*m, true));
        modules.chain(self.traits.iter().map(|(_, t)| (*t, false)))
    }

    fn unsettled_entries(
        &self,
        env: &Env,
        scope: &ModPath,
    ) -> (SmallVec<[WaitingUse; 8]>, SmallVec<[WaitingGlob; 4]>) {
        let mut uses = SmallVec::new();
        let mut globs = SmallVec::new();
        if self.waiting.is_empty() || !self.brings() {
            return (uses, globs);
        }
        // Map reachable names to `Some(stmt_idx)` when they name an uncompiled
        // trait of this list, or `None` when they name a module or non-trait.
        let mut reachable: LPooled<AHashMap<&str, Option<usize>>> = LPooled::take();
        for &m in self.modules.iter() {
            reachable.insert(m, None);
        }
        for &(si, t) in self.traits.iter() {
            if si >= self.settled_from {
                reachable.insert(t, Some(si));
            }
        }
        let mut marked: SmallVec<[bool; 8]> =
            smallvec::smallvec![false; self.waiting.len()];
        loop {
            let mut progress = false;
            for (idx, &Waiting { items, changes_later, .. }) in
                self.waiting.iter().enumerate()
            {
                if marked[idx] {
                    continue;
                }
                let depends = changes_later
                    || items.iter().any(|item| {
                        level_segment(env, scope, item)
                            .is_some_and(|(lead, _)| reachable.contains_key(lead))
                    });
                if depends {
                    marked[idx] = true;
                    progress = true;
                    for item in items.iter() {
                        let Some(bound) = item.bound_name() else { continue };
                        let trait_stmt = level_segment(env, scope, item)
                            .filter(|(_, rem)| *rem == 0)
                            .and_then(|(lead, _)| reachable.get(lead).copied().flatten());
                        reachable.entry(bound).or_insert(trait_stmt);
                    }
                }
            }
            if !progress {
                break;
            }
        }
        for (idx, &Waiting { items, .. }) in self.waiting.iter().enumerate() {
            if !marked[idx] {
                continue;
            }
            for item in items.iter() {
                let (values_only, lead_trait_stmt) = match level_segment(env, scope, item)
                {
                    Some((lead, 0)) => (false, reachable.get(lead).copied().flatten()),
                    Some((lead, 1)) => match reachable.get(lead).copied().flatten() {
                        Some(si) => (true, Some(si)),
                        None => (false, None),
                    },
                    _ => (false, None),
                };
                let path = format_compact!("{}", item.path);
                if item.is_glob() {
                    globs.push(WaitingGlob { path, values_only, lead_trait_stmt });
                } else if let Some(bound) = item.bound_name() {
                    uses.push(WaitingUse {
                        bound: bound.into(),
                        path,
                        values_only,
                        lead_trait_stmt,
                    });
                }
            }
        }
        (uses, globs)
    }

    fn record_waiting(&self, env: &mut Env, scope: &ModPath) {
        let (uses, globs) = self.unsettled_entries(env, scope);
        if !uses.is_empty() || !globs.is_empty() {
            env.update_waiting_uses(scope, uses, globs)
        }
    }

    fn drain(
        &mut self,
        env: &mut Env,
        pending: &mut Vec<PendingImport>,
        replace: bool,
        scope: &ModPath,
    ) -> Result<()> {
        let Self { waiting, traits, settled_from, .. } = self;
        let later_trait =
            |lead: &str| traits.iter().any(|(si, t)| si >= settled_from && *t == lead);
        drain_uses(env, pending, replace, scope, waiting, &later_trait)
    }

    pub(crate) fn retry_in(
        &mut self,
        env: &mut Env,
        pending: &mut Vec<PendingImport>,
        replace: bool,
        scope: &ModPath,
        settled_from: usize,
    ) -> Result<bool> {
        self.settled_from = settled_from;
        if self.waiting.is_empty() {
            return Ok(false);
        }
        // a waiting path is held back here, not by the entries of the list,
        // its own among them
        env.update_waiting_uses(scope, SmallVec::new(), SmallVec::new());
        let before = self.waiting.len();
        self.drain(env, pending, replace, scope)?;
        self.record_waiting(env, scope);
        Ok(self.waiting.len() < before)
    }

    pub(crate) fn retry(
        &mut self,
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        scope: &Scope,
        settled_from: usize,
    ) -> Result<()> {
        // CR claude for claude: [bug/low] `ReplaceImports` holds for the whole REPL
        // session, so it replaces here, and in `compile_use`, in every statement list
        // and not only the input's own. In the REPL a block or a file module may import
        // one name twice, against "file modules keep the error" in
        // design/module_system.md and the rule of one declaration per list. A module
        // that loads in the REPL is then refused in a program, and since a list's
        // `use`s all install first, a `use str::len` at the bottom changes what `len`
        // means in a function above it and the refusal lands on a correct call. Clear
        // the flag when a module body, a block or a lambda body is compiled, as the
        // runtime defaults in node/callsite/defaults.rs do. The pin
        // `replace_imports_parallel_lambda_instances_do_not_panic` and the fuzzer's
        // session `parallel-replace-imports` import one name twice in a lambda's block
        // under the flag, and change with it. probe:
        // design/review-2026-12-26/repro/t-env-a-replace-imports-in-lists.sh
        // (t-env-a-03)
        let replace = flags.contains(CFlag::ReplaceImports);
        if self.retry_in(
            &mut ctx.env,
            &mut ctx.pending_imports,
            replace,
            &scope.lexical,
            settled_from,
        )? {
            crate::recheck_pending_typedefs(ctx, crate::Completed::Use)?;
        }
        Ok(())
    }
}

/// Install every `use` the statement list `exprs` writes at `scope`,
/// before any of its statements compiles: a list's imports are in force
/// throughout it, whatever their order ([`drain_uses`]). One that cannot
/// be installed yet (its path names a trait or submodule of a module the
/// list declares, or goes through a name such a module may bring) is
/// returned in [`WaitingUses`] to retry after each module or
/// trait compiles; a `use` installed here is a no-op at its statement. An
/// import whose target does not exist yet is pending, as one a statement
/// installs is. A name the list declares twice is refused here
/// ([`Redeclared`]).
///
/// Opens the list ([`Env::open_list`]): the entry it replaces is returned
/// for [`Env::close_list`].
pub(crate) fn install_uses_in<'a>(
    env: &mut Env,
    pending: &mut Vec<PendingImport>,
    replace: bool,
    scope: &ModPath,
    module: bool,
    exprs: &[&'a Expr],
) -> Result<(WaitingUses<'a>, Option<OpenList>)> {
    let n = exprs.len();
    let uses = exprs.iter().enumerate().filter_map(|(i, e)| match &e.kind {
        ExprKind::Use { reexport, names } if module || i + 1 < n => {
            Some(Waiting::new(i, e.pos, &e.ori, *reexport, names, e.dec.as_deref()))
        }
        _ => None,
    });
    let waiting = uses.collect();
    let mut modules = SmallVec::new();
    let mut traits = SmallVec::new();
    for (i, e) in exprs.iter().enumerate() {
        declared_modules(e, &mut |name| modules.push(name.name.as_str()));
        if let ExprKind::Trait(t) = &e.kind {
            traits.push((i, t.name.as_str()));
        }
    }
    let mut wu = WaitingUses { waiting, modules, traits, settled_from: 0 };
    let later = Unsettled {
        modules: list_modules(exprs.iter().copied()),
        traits: wu.traits.iter().map(|&(i, t)| (i, t.into())).collect(),
        ..Unsettled::default()
    };
    let reopened = env.open_list(scope, later);
    if let Err(e) = wu.drain(env, pending, replace, scope) {
        env.close_list(scope, reopened);
        return Err(e);
    }
    wu.record_waiting(env, scope);
    Ok((wu, reopened))
}

pub(crate) fn install_uses<'a>(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    module: bool,
    exprs: &[&'a Expr],
) -> Result<(WaitingUses<'a>, Option<OpenList>)> {
    install_uses_in(
        &mut ctx.env,
        &mut ctx.pending_imports,
        flags.contains(CFlag::ReplaceImports),
        &scope.lexical,
        module,
        exprs,
    )
}

/// A list has compiled: of the imports pending since `mark`, drop each
/// whose target exists now. The view at a list's end sees what the list
/// declares, a module of its own included, which the check at the end of
/// the top-level statement does not.
pub(crate) fn settle_list_imports(ctx: &mut CompileCtx, mark: usize) {
    let mut i = mark;
    while i < ctx.pending_imports.len() {
        let p = &ctx.pending_imports[i];
        let e = ctx
            .env
            .names
            .get(&p.scope)
            .and_then(|sn| sn.imports.get(&p.key))
            .unwrap_or(&p.entry);
        match ctx.env.import_target_exists(e) {
            true => drop(ctx.pending_imports.remove(i)),
            false => i += 1,
        }
    }
}

/// If `item` is a bare, unrenamed package import (`use sys;`), its
/// package name. The prelude already binds every package name at `/`, so
/// `resolve_use_item` installs no entry for one and `compile_dynamic`
/// passes it to `Env::imported_view` as a package grant.
pub(super) fn bare_package_use<'a>(env: &Env, item: &'a UseItem) -> Option<&'a str> {
    if item.rename.is_some() {
        return None;
    }
    let mut parts = Path::parts(&*item.path.0);
    match (parts.next(), parts.next()) {
        (Some(pkg), None) if env.package_roots.contains(pkg) => Some(pkg),
        _ => None,
    }
}

/// Resolve one item of a `use` against the namespace table
/// ([`crate::env::Env::names`]): its module prefix, then a glob source
/// or an explicit [`ImportEntry`].
fn resolve_use_item(
    env: &mut Env,
    pos: crate::SourcePosition,
    ori: &Arc<Origin>,
    scope: &ModPath,
    item: &UseItem,
) -> Result<UseInstall> {
    let modpath = |p: &str| ModPath(Path::from(ArcStr::from(p)));
    let parts: LPooled<Vec<&str>> = Path::parts(&*item.path.0).collect();
    let Some((&base, prefix)) = parts.split_last() else { bail!("use: empty path") };
    let key: &str = item.bound_name().unwrap_or(base);
    if let Some(g) = use_glob(env, scope, item)? {
        return Ok(UseInstall::Glob(g));
    }
    let anchor = env.use_anchor(scope, prefix)?;
    let (target, keyword_anchored) = match anchor {
        Some(UseAnchor::Chain(a)) => (modpath(a), true),
        Some(UseAnchor::Module(m)) => (m, false),
        None => {
            // `use m;` — a single segment names a module; importing
            // it means importing the name from its parent
            let p = ModPath(Path::from_iter([base]));
            match env.resolve_module(scope, &p)? {
                Some(m) => (modpath(Path::dirname(&*m).unwrap_or("/")), false),
                None => bail!("use: no module `{base}` in scope"),
            }
        }
    };
    let name_at = match &item.rename {
        Some(n) => n.pos_or(pos),
        None => item.at.0.last().copied().unwrap_or(pos),
    };
    let entry = ImportEntry {
        scope: target,
        name: base.into(),
        keyword_anchored,
        pos,
        ori: ori.clone(),
        name_at,
        used: Default::default(),
    };
    // the prelude already provides every package name as a path root
    if &**entry.scope == "/" && bare_package_use(env, item).is_some() {
        return Ok(UseInstall::Nothing);
    }
    if env.ide.is_lsp() {
        let canonical = ModPath(entry.scope.append(&entry.name));
        env.push_module_reference(ModuleRefSite {
            pos,
            ori: ori.clone(),
            name: item.path.clone(),
            canonical,
            def_ori: None,
            segments: Some(item.at.clone()),
        });
    }
    Ok(UseInstall::Import { key: key.into(), entry })
}

/// The imports of a `use` a lowering reads by the paths they name, which no
/// lookup goes through.
fn mark_read(env: &Env, scope: &ModPath, dec: Option<&Decorations>) {
    let attrs = dec.iter().flat_map(|d| d.attrs.iter());
    for arg in attrs.filter(|a| a.name == SEQ_READS).flat_map(|a| a.args.iter()) {
        if let ExprKind::Constant(Value::String(n)) = &arg.kind {
            env.mark_import_used(scope, n)
        }
    }
}

/// Compile the items of a `use` statement, or of a signature's `use`,
/// into the namespace table at `scope`. Every item's prefix resolves
/// against the scope as it stood before the statement: an item never
/// sees a name its sibling installs. A statement the table holds already
/// installs nothing: a `.gxi` use is registered by the signature and again
/// where it is spliced into the body, and a function's body is compiled
/// again, over the table its check made, for each instance.
pub(crate) fn compile_use_items_at(
    env: &mut Env,
    pending: &mut Vec<PendingImport>,
    pos: crate::SourcePosition,
    ori: &Arc<Origin>,
    scope: &ModPath,
    replace: bool,
    reexport: bool,
    items: &[UseItem],
) -> Result<()> {
    if reexport {
        bail!("re-exports (`pub use`) are not yet supported")
    }
    let site = UseSite { pos, ori: ori.clone() };
    if env.use_installed(scope, &site) {
        return Ok(());
    }
    let installs = items
        .iter()
        .map(|item| resolve_use_item(env, pos, ori, scope, item))
        .collect::<Result<LPooled<Vec<_>>>>()?;
    for install in installs.iter() {
        match install {
            UseInstall::Nothing => (),
            UseInstall::Glob(g) => env.import_glob(scope, g.clone()),
            UseInstall::Import { key, entry } => {
                if !env.import_target_exists(entry) {
                    pending.push(PendingImport {
                        scope: scope.clone(),
                        key: key.clone(),
                        entry: entry.clone(),
                        pos,
                        ori: ori.clone(),
                    });
                }
                env.import(scope, key, entry.clone(), replace)?
            }
        }
    }
    env.record_use(scope, site);
    Ok(())
}

/// Compile a `use` statement: every item registers in the namespace
/// table; the graph gets a [`Nop`].
pub(crate) fn compile_use(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    spec: Arc<Expr>,
    scope: &Scope,
    reexport: bool,
    items: &Arc<[UseItem]>,
) -> Result<Node> {
    compile_use_items_at(
        &mut ctx.env,
        &mut ctx.pending_imports,
        spec.pos,
        &spec.ori,
        &scope.lexical,
        flags.contains(CFlag::ReplaceImports),
        reexport,
        items,
    )
    .at(&spec)?;
    mark_read(&ctx.env, &scope.lexical, spec.dec.as_deref());
    crate::recheck_pending_typedefs(ctx, crate::Completed::Use)?;
    Ok(Nop::new(Type::Bottom))
}
