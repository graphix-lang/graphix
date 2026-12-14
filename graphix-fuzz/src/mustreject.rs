//! Must-reject mutation (`design/must_reject.md`): take a program the
//! checker accepts and its checked types, apply ONE mutation a rule says
//! the checker must refuse, and require the refusal where the mutation
//! or its rigid consumer is. Families 1 (monomorphic reuse), 2 (rigid
//! variables), 3 (a bounded variable at a call), 4 (widening into a rigid
//! consumer), 5 (variant widening), 6 (retyping a let), 7 (labels), 8
//! (a function bound), 9 (writable references), 10 (one runtime form),
//! 11 (an abstract type's parameter), 13 (escaping `&mut`/contravariant
//! param), 14 (contravariant/invariant typedef subtyping), 15 (`?` over
//! unguarded rigid variables without `NoError`), 16 (trait-bound type
//! arguments), 17 (alias orphan/coherence bypass), 18 (non-contractive
//! and expansive forward typedefs), and 19 (abstract `Cast` violations).

use crate::{mutate, typemorph};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use graphix_compiler::{
    Gc, GcSlice, SourcePosition,
    env::Env,
    expr::{
        ApplyExpr, Arg, ArgKind, BinOp, BindExpr, Expr, ExprKind, ImplExpr, ImplHead,
        LambdaBody, LambdaExpr, ModPath, ModuleKind, Name, Origin, Pattern, SelectExpr,
        Sig, SigItem, Source, StructurePattern, TraitExpr, TypeDefBody, TypeDefExpr,
        WrittenAt, parser,
    },
    ide::ExprTypeSite,
    typ::{
        Bound, DefaultType, FnArgKind, FnArgType, FnType, Mutability, TVar, Type, TypeRef,
    },
};
use netidx_core::path::Path;
use netidx_value::Typ;
use poolshark::local::LPooled;
use triomphe::Arc;

/// A must-reject family.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Family {
    MonoReuse,
    RigidVar,
    SharedVar,
    WidenConsumer,
    WidenHop,
    VariantWiden,
    Retype,
    LabelUnknown,
    LabelMissing,
    LabelDefault,
    FunctionBound,
    RefWrite,
    RefWiden,
    SameForm,
    AbstractParam,
    EscapeMut,
    VarianceCoerce,
    QopNoError,
    TraitBoundArgs,
    AliasOrphan,
    NonContractive,
    AbstractCast,
    AbstractWholeCapture,
    PartialStructAny,
}

impl Family {
    pub const ALL: [Family; 24] = [
        Family::MonoReuse,
        Family::RigidVar,
        Family::SharedVar,
        Family::LabelUnknown,
        Family::LabelMissing,
        Family::LabelDefault,
        Family::WidenConsumer,
        Family::WidenHop,
        Family::VariantWiden,
        Family::Retype,
        Family::FunctionBound,
        Family::RefWrite,
        Family::RefWiden,
        Family::SameForm,
        Family::AbstractParam,
        Family::EscapeMut,
        Family::VarianceCoerce,
        Family::QopNoError,
        Family::TraitBoundArgs,
        Family::AliasOrphan,
        Family::NonContractive,
        Family::AbstractCast,
        Family::AbstractWholeCapture,
        Family::PartialStructAny,
    ];
}

impl Family {
    /// Whether `head`, a refusal's message, is one this family's rule
    /// gives: a refusal at the right site for another reason (a dead arm
    /// the mutation added) would hide the rule's regression.
    pub fn refuses_with(self, head: &str) -> bool {
        let says: &[&str] = match self {
            Family::MonoReuse => &["does not contain", "and no value is both"],
            Family::RigidVar => &[
                "unbound",
                "which the signature does not declare",
                "but the declared variable",
            ],
            // a variable a select tests takes what the select's arms do
            Family::SharedVar => &["does not contain", "missing match cases"],
            Family::AbstractParam => &["does not contain"],
            // a call of a function value the check types says "no argument"
            Family::LabelUnknown => &["unknown labeled argument", "no argument #"],
            Family::LabelMissing => &["missing required argument"],
            Family::LabelDefault => {
                &["missing required argument", "does not contain fn(", "is required"]
            }
            Family::WidenConsumer | Family::WidenHop => &[
                "does not contain",
                "missing match cases",
                "cannot hold",
                "cannot compute",
                "cannot compare",
                "cannot order",
                "expected struct not",
                "is not a struct",
                "must be one type",
                "has no field",
                "the members' fields differ",
                "not decided at this select",
                "not decided at this let",
                "not decided at this parameter",
                "matches more than one member",
            ],
            Family::VariantWiden => &["missing match cases"],
            Family::Retype => &[
                "missing match cases",
                "cannot hold",
                "cannot compute",
                "cannot compare",
                "cannot order",
                "does not contain",
                "will never match",
                "refuses",
                "the same runtime form",
            ],
            Family::FunctionBound => &["must be Function here"],
            Family::RefWrite => &["read-only reference", "does not contain &"],
            Family::RefWiden => &["does not contain", "missing match cases"],
            Family::SameForm => &["the same runtime form"],
            Family::EscapeMut => &["declared type variable meets a value from outside"],
            Family::VarianceCoerce => &["does not contain"],
            Family::QopNoError => &["NoError"],
            Family::TraitBoundArgs => &["takes no type arguments"],
            Family::AliasOrphan => &[
                "a union is never an implementation target",
                "not an implementation target",
                "a trait is not an implementation target",
                "must live in the type's package",
                "a dynamic module may only implement",
            ],
            Family::NonContractive => &["refers back to itself", "grows its parameter"],
            Family::AbstractCast => &[
                "has no Cast implementation",
                "its representation holds a function or a reference",
            ],
            Family::AbstractWholeCapture => &["needs its instance"],
            Family::PartialStructAny => &["a partial struct pattern"],
        };
        says.iter().any(|s| head.contains(s))
    }
}

impl std::fmt::Display for Family {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(match self {
            Family::MonoReuse => "mono-reuse",
            Family::RigidVar => "rigid-var",
            Family::SharedVar => "shared-var",
            Family::LabelUnknown => "label-unknown",
            Family::LabelMissing => "label-missing",
            Family::LabelDefault => "label-default",
            Family::WidenConsumer => "widen-consumer",
            Family::WidenHop => "widen-hop",
            Family::VariantWiden => "variant-widen",
            Family::Retype => "retype",
            Family::FunctionBound => "function-bound",
            Family::RefWrite => "ref-write",
            Family::RefWiden => "ref-widen",
            Family::SameForm => "same-form",
            Family::AbstractParam => "abstract-param",
            Family::EscapeMut => "escape-mut",
            Family::VarianceCoerce => "variance-coerce",
            Family::QopNoError => "qop-no-error",
            Family::TraitBoundArgs => "trait-bound-args",
            Family::AliasOrphan => "alias-orphan",
            Family::NonContractive => "non-contractive",
            Family::AbstractCast => "abstract-cast",
            Family::AbstractWholeCapture => "abstract-whole-capture",
            Family::PartialStructAny => "partial-struct-any",
        })
    }
}

/// A span of the body, `[start, end)`.
pub type Span = (SourcePosition, SourcePosition);

/// One mutant: its body, and the spans a right refusal falls in (the
/// mutation or its rigid consumer).
pub struct RejectProbe {
    pub family: Family,
    pub site: usize,
    pub body: String,
    pub expect: Vec<Span>,
    /// The expected sites' shapes ([`shape`]): what an accepted mutant
    /// slipped past, so one family's leaks split by what they reached.
    pub reached: String,
    /// The mutant's ordinal among its family's at its site.
    pub nth: usize,
}

impl RejectProbe {
    pub fn id(&self) -> String {
        match self.nth {
            0 => format!("{}#{}", self.family, self.site),
            n => format!("{}#{}.{n}", self.family, self.site),
        }
    }

    /// Whether a refusal at `pos` (body coordinates) is where the
    /// mutation's argument says it must be.
    pub fn right_site(&self, pos: SourcePosition) -> bool {
        let key = |p: SourcePosition| (p.line, p.column);
        self.expect.iter().any(|(s, e)| key(*s) <= key(pos) && key(pos) < key(*e))
    }
}

/// The base's checked types by body span; nodes sharing a span share an
/// entry.
pub struct TypeMap(AHashMap<(i32, i32, i32, i32), Entry>);

#[derive(Default)]
struct Entry {
    types: Vec<Type>,
    /// A node here had a type its uses decided (`ExprTypeSite::cell`).
    cell: bool,
    /// A reference here names a function whose declared type leaves part
    /// of its result to its uses ([`open_return`]).
    open_return: bool,
    /// The declared type of the binding a reference here names: a
    /// generic function's signature, where `types` holds the instance.
    declared: Option<Type>,
}

impl TypeMap {
    /// From a check's sites in the subject's module `module`, and the
    /// check's `env`, which holds each reference's binding.
    pub fn new(sites: &[ExprTypeSite], env: &Env, module: &str) -> Self {
        let mut map: AHashMap<(i32, i32, i32, i32), Entry> = AHashMap::new();
        for s in sites.iter().filter(|s| in_module(&s.ori, module)) {
            let Some(end) = s.end else { continue };
            let (a, b) = (to_body(s.pos), to_body(end));
            let e = map.entry((a.line, a.column, b.line, b.column)).or_default();
            e.types.push(s.typ.clone());
            e.cell |= s.cell;
            let bound = s.bind.and_then(|id| env.by_id.get(&id));
            e.open_return |= bound.is_some_and(|b| open_return(&b.typ));
            if e.declared.is_none() {
                e.declared = bound.map(|b| b.typ.clone())
            }
        }
        TypeMap(map)
    }

    fn entry(&self, e: &Expr) -> Option<&Entry> {
        let end = e.end.get()?;
        self.0.get(&(e.pos.line, e.pos.column, end.line, end.column))
    }

    pub(crate) fn of(&self, e: &Expr) -> &[Type] {
        self.entry(e).map_or(&[], |x| &x.types[..])
    }

    fn cell(&self, e: &Expr) -> bool {
        self.entry(e).is_some_and(|x| x.cell)
    }

    fn open_return(&self, f: &Expr) -> bool {
        self.entry(typemorph::unparen(f)).is_some_and(|x| x.open_return)
    }

    /// The declared function type of the binding the callee `f` names.
    fn declared(&self, f: &Expr) -> Option<graphix_compiler::Gc<FnType>> {
        let t = self.entry(typemorph::unparen(f))?.declared.as_ref()?;
        t.with_deref(|d| match d {
            Some(Type::Fn(ft)) => Some(ft.clone()),
            _ => None,
        })
    }
}

/// Whether `t` is a function type whose return holds an open cell that no
/// parameter holds, nor the bound of one a parameter holds, nor anything
/// bounds from below (an abstract's parameter, which its payload does):
/// no argument decides it, so a call's uses do (`list::nil`'s element, a
/// type-directed read's `'b: Concrete` target).
fn open_return(t: &Type) -> bool {
    t.with_deref(|d| match d {
        Some(Type::Fn(ft)) => {
            let mut held: LPooled<AHashMap<usize, TVar>> = LPooled::take();
            for p in ft.args.iter().map(|a| &a.typ).chain(&ft.vargs) {
                open_cells(p, true, &mut held)
            }
            let mut ret: LPooled<AHashMap<usize, TVar>> = LPooled::take();
            open_cells(&ft.rtype, false, &mut ret);
            ret.iter().any(|(c, tv)| !held.contains_key(c) && tv.cell_lower().is_empty())
        }
        _ => false,
    })
}

/// The open cells `t` holds, by identity, bindings followed; with
/// `bounds`, those each one's bound holds too.
fn open_cells(t: &Type, bounds: bool, out: &mut AHashMap<usize, TVar>) {
    match t {
        Type::TVar(tv) => match tv.open_cell() {
            Some(c) => {
                if out.insert(c.cell_addr(), c.clone()).is_none() && bounds {
                    for b in c.cell_above() {
                        open_cells(&b, bounds, out)
                    }
                }
            }
            None => {
                if let Some(b) = tv.binding() {
                    open_cells(&b, bounds, out)
                }
            }
        },
        t => t.for_each_child(&mut |c| open_cells(c, bounds, out)),
    }
}

/// Whether `ori` is the VFS module named `module` (its origin is the
/// module's path).
pub fn in_module(ori: &Origin, module: &str) -> bool {
    matches!(&ori.source, Source::Vfs(m) if netidx_core::path::Path::basename(m) == Some(module))
}

/// A module-file position as a body position: the body starts on the
/// module's second line.
pub fn to_body(p: SourcePosition) -> SourcePosition {
    SourcePosition { line: p.line - 1, column: p.column }
}

/// Where each expression of the module `module` that the refusal `e`
/// passed through starts, read off the frames as they print (an error's
/// chain gives a frame's text, not the frame).
pub fn passed(e: &anyhow::Error, module: &str) -> Vec<SourcePosition> {
    let frame = |text: String| -> Option<SourcePosition> {
        let (line, rest) = text.strip_prefix("at: line: ")?.split_once(", column: ")?;
        let digits = rest.find(|c: char| !c.is_ascii_digit()).unwrap_or(rest.len());
        let (column, rest) = rest.split_at(digits);
        let rest = rest.strip_prefix(" in module ")?;
        let path = rest.split_once(',').map_or(rest, |(path, _)| path);
        (netidx_core::path::Path::basename(path) == Some(module)).then_some(
            SourcePosition { line: line.parse().ok()?, column: column.parse().ok()? },
        )
    };
    e.chain().filter_map(|c| frame(c.to_string())).collect()
}

fn span(e: &Expr) -> Option<Span> {
    e.end.get().map(|end| (e.pos, end))
}

/// A single primitive type, the only kind whose disjointness is taken on
/// sight (two different ones never contain each other).
fn primitive(t: &Type) -> Option<Typ> {
    t.with_deref(|d| match d {
        Some(Type::Primitive(p)) if p.len() == 1 => p.iter().next(),
        _ => None,
    })
}

/// A function type's first positional parameter, the one a call's first
/// positional argument types.
fn first_param(t: &Type) -> Option<Type> {
    t.with_deref(|d| match d {
        Some(Type::Fn(ft)) => {
            ft.args.iter().find(|a| a.is_positional()).map(|a| a.typ.clone())
        }
        _ => None,
    })
}

/// The probe for mutant `cand`, its expected spans read off the mutant as
/// printed and reparsed (the spans the checker reports), or `None` when
/// the print does not read back as the mutant.
fn finish(
    family: Family,
    site: usize,
    cand: &Expr,
    expect: impl FnOnce(&Expr, &[Expr]) -> Vec<Option<Span>>,
) -> Option<RejectProbe> {
    let body = cand.to_string();
    let back = mutate::parse(&body).filter(|b| b == cand)?;
    let pre = mutate::preorder(&back);
    let expect: Vec<Span> = expect(&back, &pre).into_iter().flatten().collect();
    let mut shapes: Vec<&str> = expect
        .iter()
        .filter_map(|sp| pre.iter().find(|e| span(e) == Some(*sp)).map(shape))
        .collect();
    shapes.dedup();
    let reached = shapes.join(", ");
    Some(RejectProbe { family, site, body, expect, reached, nth: 0 })
}

/// An expected site by its kind: the operator, or what it is.
fn shape(e: &Expr) -> &'static str {
    match &e.kind {
        ExprKind::BinOp { op, .. } => op.token(),
        ExprKind::Apply(_) => "call",
        ExprKind::StructRef { .. } => "field read",
        ExprKind::Select(_) => "select",
        ExprKind::Bind(_) => "let",
        ExprKind::Connect { .. } => "write",
        ExprKind::Lambda(_) => "lambda",
        _ => "expression",
    }
}

/// Statement `i` of a block.
fn nth_stmt(root: &Expr, i: usize) -> Option<&Expr> {
    match &root.kind {
        ExprKind::Block { exprs } => exprs.get(i),
        _ => None,
    }
}

/// Every mutant of `body` the families take, up to `cap` per family.
/// `modules` names the subject's own file modules.
pub fn probes(
    body: &str,
    types: &TypeMap,
    modules: &[&str],
    cap: usize,
) -> Vec<RejectProbe> {
    if typemorph::holds_synthetic(body) {
        return Vec::new();
    }
    let Some(root) = mutate::parse_body(body) else { return Vec::new() };
    let pre = mutate::preorder(&root);
    let mut out = Vec::new();
    mono_reuse(&root, &pre, types, cap, &mut out);
    rigid_var(&root, cap, &mut out);
    shared_var(&root, &pre, types, cap, &mut out);
    labels(&root, &pre, types, cap, &mut out);
    widen_consumer(&root, &pre, types, modules, cap, &mut out);
    widen_through_let(&root, &pre, types, cap, &mut out);
    variant_widen(&root, &pre, types, cap, &mut out);
    retype(&root, &pre, types, cap, &mut out);
    function_bound(&root, &pre, types, cap, &mut out);
    references(&root, types, cap, &mut out);
    same_form(&root, &pre, types, cap, &mut out);
    abstract_param(&root, &pre, types, cap, &mut out);
    escape_mut(&root, cap, &mut out);
    variance_coerce(&root, types, cap, &mut out);
    qop_no_error(&root, &pre, cap, &mut out);
    trait_bound_args(&root, &pre, cap, &mut out);
    alias_orphan(&root, cap, &mut out);
    non_contractive(&root, &pre, cap, &mut out);
    abstract_cast(&root, &pre, types, cap, &mut out);
    abstract_whole_capture(&root, cap, &mut out);
    partial_struct_any(&root, cap, &mut out);
    // at most `cap` of each family's, each id its own
    let mut kept: Vec<RejectProbe> = Vec::with_capacity(out.len());
    for mut p in out {
        let family = kept.iter().filter(|k| k.family == p.family);
        if family.clone().count() < cap {
            p.nth = family.filter(|k| k.site == p.site).count();
            kept.push(p);
        }
    }
    kept
}

/// Family 10. A select over a concrete scrutinee `s` of type `T` becomes
/// `select <&s or &u> { &T as r => select *r { arms }, _ => never() }`,
/// `u` a literal of a type disjoint from `T`: two references have one
/// runtime form, so no arm may tell them apart. Right site: the outer
/// select.
fn same_form(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    const R: &str = "tm__ref";
    let mut taken = 0usize;
    for i in spread(pre.len()) {
        if taken >= cap {
            break;
        }
        let e = &pre[i];
        let ExprKind::Select(se) = &e.kind else { continue };
        let Some(t) = types.of(&se.arg).first() else { continue };
        // a type test over a function is refused by its own rule first
        let holds_fn = holds(t, &|d| matches!(d, Type::Fn(_)));
        if !concrete(t) || opaque(t) || holds_fn || typemorph::leaks_binds(&se.arg) {
            continue;
        }
        let Some(u) = disjoint_literal(t) else { continue };
        let by_ref =
            |e: Expr| ExprKind::ByRef(Mutability::Shared, Arc::new(e)).to_expr_nopos();
        let deref = ExprKind::Deref(Arc::new(
            ExprKind::Ref { name: ModPath::from([R]) }.to_expr_nopos(),
        ))
        .to_expr_nopos();
        let inner =
            ExprKind::Select(SelectExpr { arg: Arc::new(deref), arms: se.arms.clone() })
                .to_expr_nopos();
        let test = Pattern {
            type_predicate: Some(Type::ByRef(
                Mutability::Shared,
                graphix_compiler::Gc::new(t.resolve_tvars()),
            )),
            structure_predicate: StructurePattern::Bind(Name::from(R)),
            guard: None,
            pos: WrittenAt::NOWHERE,
            end: WrittenAt::NOWHERE,
        };
        let ignore = Pattern {
            type_predicate: None,
            structure_predicate: StructurePattern::Ignore,
            guard: None,
            pos: WrittenAt::NOWHERE,
            end: WrittenAt::NOWHERE,
        };
        let never =
            ExprKind::Never { typ: None, args: Arc::from_iter([]) }.to_expr_nopos();
        let sel = ExprKind::Select(SelectExpr {
            arg: Arc::new(widen(&by_ref((*se.arg).clone()), by_ref(u))),
            arms: Arc::from_iter([(test, inner), (ignore, never)]),
        })
        .to_expr(e.pos);
        let cand = mutate::replace(root, i, &sel);
        out.extend(finish(Family::SameForm, i, &cand, |_, pre| {
            vec![pre.get(i).and_then(span)]
        }));
        taken += 1;
    }
}

/// Family 9. A statement `let r = &mut x` over a binding `x`. (a) When a
/// later statement writes `*r <- ..`, the `&mut` becomes `&`: a write
/// needs a writable reference. Right site: the write, or a statement
/// before it that uses `r` (a call taking `&mut`). (b) When the map
/// shows `x` a concrete primitive and a later statement computes with
/// `x`, the let is annotated `&mut Any`: a writable reference is
/// invariant, so `x` is `Any`, which arithmetic refuses. Right site: the
/// let, a statement that uses `r`, or one from `x`'s own let on that reads
/// `x` or a binding built from it: `x` is an `Any` from where it is bound.
fn references(root: &Expr, types: &TypeMap, cap: usize, out: &mut Vec<RejectProbe>) {
    let ExprKind::Block { exprs: stmts } = &root.kind else { return };
    let (mut writes, mut widens) = (0usize, 0usize);
    for (si, stmt) in stmts.iter().enumerate() {
        let ExprKind::Bind(b) = &stmt.kind else { continue };
        let (StructurePattern::Bind(r), None) = (&b.pattern, &b.typ) else { continue };
        let ExprKind::ByRef(Mutability::Mut, x) = &b.value.kind else { continue };
        if !matches!(x.kind, ExprKind::Ref { .. }) {
            continue;
        }
        let rebind = |typ: Option<Type>, value: Expr| {
            let mut stmts = stmts.to_vec();
            stmts[si] =
                ExprKind::Bind(Arc::new(BindExpr { typ, value, ..(**b).clone() }))
                    .to_expr(stmt.pos);
            ExprKind::Block { exprs: Arc::from_iter(stmts) }.to_expr_nopos()
        };
        let later = &stmts[si + 1..];
        let writer = later.iter().position(|s| {
            matches!(&s.kind, ExprKind::Connect { name, deref: true, .. }
                if name.to_string() == *r.name)
        });
        if let Some(w) = writer
            && writes < cap
            && !later[..w].iter().any(|s| typemorph::binds_after(s, &r.name))
        {
            let shared =
                ExprKind::ByRef(Mutability::Shared, x.clone()).to_expr(b.value.pos);
            let cand = rebind(None, shared);
            // a use of `r` or an alias built from it before the write may need it writable too
            let mut sites = affected_stmts(&stmts[..=si + 1 + w], si, &r.name);
            sites.retain(|&k| k > si);
            if !sites.contains(&(si + 1 + w)) {
                sites.push(si + 1 + w);
            }
            out.extend(finish(Family::RefWrite, si, &cand, |back, _| {
                sites.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
            }));
            writes += 1;
        }
        let pinned =
            types.of(x).first().is_some_and(|t| concrete(t) && primitive(t).is_some());
        let ExprKind::Ref { name: referent } = &x.kind else { continue };
        let referent = referent.to_string();
        let is_x = |e: &Expr| matches!(&e.kind, ExprKind::Ref { name } if name.to_string() == referent);
        // an arithmetic use the referent's own binding reaches
        let mut computes = false;
        for s in later {
            typemorph::for_each_reached(s, &referent, true, &mut 0, &mut |_, n| {
                computes |= matches!(&n.kind, ExprKind::BinOp { op, lhs, rhs }
                    if arith_or_compare(*op) && !comparison(*op) && (is_x(lhs) || is_x(rhs)))
            });
            if typemorph::binds_after(s, &referent) {
                break;
            }
        }
        // a referent whose uses decide its type: the annotation would decide it
        if pinned && computes && !open_init(types, stmts, si, x) && widens < cap {
            let any = Type::ByRef(Mutability::Mut, graphix_compiler::Gc::new(Type::Any));
            let cand = rebind(Some(any), b.value.clone());
            // the reference is a `&mut Any` to whatever takes it, too
            let bound = earlier_let(stmts, si, x).map_or(si, |(j, _)| j);
            let mut sites = affected_stmts(stmts, bound, &referent);
            sites.extend(affected_stmts(stmts, si, &r.name));
            sites.sort_unstable();
            sites.dedup();
            out.extend(finish(Family::RefWiden, si, &cand, |back, _| {
                sites.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
            }));
            widens += 1;
        }
    }
}

/// Family 11. A statement `let v = e` the map types `B<i64>`, a
/// generated module's parameterized abstract type: the let is annotated
/// `m::B<string>`. A constructed value's parameter holds its payload's
/// type, and an abstract type's parameters are invariant, whatever its
/// rep does with them. The map does not name the module:
/// it is the one whose `mkb`/`unb` the body reaches, or with several,
/// the one whose `mkb` the let calls. A value with a leaf its uses typed
/// is skipped: the annotation would decide it. Right site: the let and
/// every statement that reads its name, or the let of a binding its value
/// reads and every statement that reads that binding (one decided after
/// this let meets the annotation where its own value arrives, or where a
/// later use asks another type of it or of the annotated name).
fn abstract_param(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let ExprKind::Block { exprs: stmts } = &root.kind else { return };
    let ctor_module = |e: &Expr| match &e.kind {
        ExprKind::Ref { name } => {
            let name = name.to_string();
            ["::mkb", "::unb"].iter().find_map(|s| name.strip_suffix(s).map(String::from))
        }
        _ => None,
    };
    let mut modules: Vec<String> = pre.iter().filter_map(ctor_module).collect();
    modules.sort();
    modules.dedup();
    let mut n = 0usize;
    for (si, stmt) in stmts.iter().enumerate() {
        if n >= cap {
            break;
        }
        let ExprKind::Bind(b) = &stmt.kind else { continue };
        let (StructurePattern::Bind(_), None) = (&b.pattern, &b.typ) else { continue };
        let boxed_i64 = types.of(&b.value).first().is_some_and(|t| {
            t.to_string() == "B<i64>" && matches!(t, Type::Abstract { .. })
        });
        // an annotation decides a parameter an open initializer left open
        if !boxed_i64 || open_init(types, stmts, si, &b.value) {
            continue;
        }
        let module = match &modules[..] {
            [m] => m.clone(),
            _ => match &b.value.kind {
                ExprKind::Apply(a) => match ctor_module(&a.function) {
                    Some(m) => m,
                    None => continue,
                },
                _ => continue,
            },
        };
        let Ok(widened) = parser::parse_type(&format!("{module}::B<string>")) else {
            continue;
        };
        let StructurePattern::Bind(own) = &b.pattern else { continue };
        let mut sites = affected_stmts(stmts, si, &own.name);
        // the bindings the value reads, and those theirs read: one a `?`
        // or a select still decides takes the refusal at its own let
        let mut read: Vec<(usize, &Expr)> = vec![(si, &b.value)];
        let mut met: Vec<usize> = Vec::new();
        while let Some((before, value)) = read.pop() {
            let mut found: Vec<(usize, &BindExpr)> = Vec::new();
            value.fold((), &mut |(), n| found.extend(earlier_let(stmts, before, n)));
            for (j, from) in found {
                if let StructurePattern::Bind(name) = &from.pattern
                    && !met.contains(&j)
                {
                    met.push(j);
                    sites.extend(affected_stmts(stmts, j, &name.name));
                    read.push((j, &from.value))
                }
            }
        }
        sites.sort_unstable();
        sites.dedup();
        let mut stmts = stmts.to_vec();
        stmts[si] =
            ExprKind::Bind(Arc::new(BindExpr { typ: Some(widened), ..(**b).clone() }))
                .to_expr(stmt.pos);
        let cand = ExprKind::Block { exprs: Arc::from_iter(stmts) }.to_expr_nopos();
        out.extend(finish(Family::AbstractParam, si, &cand, |back, _| {
            sites.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
        }));
        n += 1;
    }
}

/// `e` widened by `u`: `select (i64:1 == i64:1) { true => e, false => u }`,
/// typed the union of the two whatever the scrutinee's value.
fn widen(e: &Expr, u: Expr) -> Expr {
    let one =
        || Arc::new(ExprKind::Constant(netidx_value::Value::I64(1)).to_expr_nopos());
    ExprKind::Select(SelectExpr {
        arg: Arc::new(
            ExprKind::BinOp { op: BinOp::Eq, lhs: one(), rhs: one() }.to_expr_nopos(),
        ),
        arms: Arc::from_iter([(bool_arm(true), e.clone()), (bool_arm(false), u)]),
    })
    .to_expr_nopos()
}

/// A literal whose type `t` neither contains nor is contained by: a
/// primitive `t` lacks, or a string beside anything that is not a
/// primitive. `None` for a type that could hold anything.
fn disjoint_literal(t: &Type) -> Option<Expr> {
    use netidx_value::Value;
    let prim = t.with_deref(|d| match d {
        Some(Type::Primitive(p)) => Some(Some(*p)),
        Some(Type::Struct(_) | Type::Tuple(_) | Type::Array(_) | Type::Map { .. }) => {
            Some(None)
        }
        _ => None,
    })?;
    let v = match prim {
        None => Value::String(ArcStr::from("tm")),
        Some(p) => {
            [
                (Typ::String, Value::String(ArcStr::from("tm"))),
                (Typ::Bool, Value::Bool(true)),
                (Typ::I64, Value::I64(7)),
            ]
            .into_iter()
            .find(|(k, _)| !p.contains(*k))?
            .1
        }
    };
    Some(ExprKind::Constant(v).to_expr_nopos())
}

/// Whether `t` is a set of primitives or names a class of them (`Number`,
/// `Int`, ..): a bound only those primitives meet.
fn primitive_class(t: &Type) -> bool {
    const CLASSES: [&str; 6] = ["Number", "Real", "Float", "Int", "Uint", "Sint"];
    match t {
        Type::Primitive(_) => true,
        Type::Ref(r) => {
            r.params.is_empty()
                && netidx_core::path::Path::basename(&r.name.0)
                    .is_some_and(|n| CLASSES.contains(&n))
        }
        _ => false,
    }
}

fn concrete(t: &Type) -> bool {
    t.resolve_tvars().tvar_free()
}

/// Whether `t` holds `Any`, an abstract type or a type name anywhere: a
/// part whose runtime form the map does not show.
fn opaque(t: &Type) -> bool {
    holds(t, &|d| matches!(d, Type::Any | Type::Abstract { .. } | Type::Ref(_)))
}

/// Whether the written type `t` names the variable `name`.
fn names(t: &Type, name: &str) -> bool {
    let mut found = matches!(t, Type::TVar(tv) if &*tv.name == name);
    t.for_each_child(&mut |c| found |= names(c, name));
    found
}

/// The variables `l` declares that its signature holds: one a parameter,
/// the return or the throws names, or the bound of one held.
fn held_constraints(l: &LambdaExpr) -> Arc<[(TVar, Type)]> {
    let written = || {
        let args = l.args.iter().filter_map(|a| a.constraint.as_ref());
        args.chain(l.vargs.iter().flatten()).chain(&l.rtype).chain(&l.throws)
    };
    let name = |i: usize| &*l.constraints[i].0.name;
    let mut held: Vec<bool> =
        (0..l.constraints.len()).map(|i| written().any(|t| names(t, name(i)))).collect();
    while let Some(i) = (0..held.len()).find(|i| {
        let bounds = l.constraints.iter().zip(&held).filter(|(_, h)| **h);
        !held[*i] && bounds.map(|((_, b), _)| b).any(|b| names(b, name(*i)))
    }) {
        held[i] = true;
    }
    l.constraints.iter().zip(held).filter(|(_, h)| *h).map(|(c, _)| c.clone()).collect()
}

/// Whether `t` or a part of it satisfies `p`; a function's parts are not
/// walked.
fn holds(t: &Type, p: &impl Fn(&Type) -> bool) -> bool {
    t.with_deref(|d| match d {
        None => false,
        Some(d) if p(d) => true,
        Some(Type::Set(ts) | Type::Tuple(ts)) => ts.iter().any(|t| holds(t, p)),
        Some(Type::Struct(fs)) => fs.iter().any(|(_, t, _)| holds(t, p)),
        Some(Type::Variant(_, ts, _)) => ts.iter().any(|t| holds(t, p)),
        Some(Type::Array(t) | Type::List(t) | Type::Error(t) | Type::ByRef(_, t)) => {
            holds(t, p)
        }
        Some(Type::Map(m)) => holds(&m.key, p) || holds(&m.value, p),
        Some(_) => false,
    })
}

enum OpenScope<'a> {
    Block(&'a [Expr], usize),
    Names(Vec<CompactString>),
}

/// Resolve `r` to the binding in force across `scopes`: returns `Some((depth, j, bind))`
/// when it names a plain `let` in `scopes[depth]` (a `Block`), or `None` when shadowed
/// by an inner pattern/non-simple bind or unbound in `scopes`.
fn resolve_let<'a>(
    scopes: &[OpenScope<'a>],
    r: &Expr,
) -> Option<(usize, usize, &'a BindExpr)> {
    let ExprKind::Ref { name } = &typemorph::unparen(r).kind else { return None };
    let name = name.to_string();
    for (depth, scope) in scopes.iter().enumerate().rev() {
        match scope {
            OpenScope::Names(ns) => {
                if ns.iter().any(|n| n.as_str() == name) {
                    return None;
                }
            }
            OpenScope::Block(blk, idx) => {
                for (j, s) in blk[..(*idx).min(blk.len())].iter().enumerate().rev() {
                    if let ExprKind::Bind(d) = &s.kind
                        && matches!(&d.pattern, StructurePattern::Bind(n) if *n.name == name)
                    {
                        return Some((depth, j, &**d));
                    }
                    if typemorph::binds_after(s, &name) {
                        return None;
                    }
                }
            }
        }
    }
    None
}

/// Whether `value`, the initializer of a statement at `si` in `block`, is
/// over ⊥: its type a cell its uses decide, so a writer or an annotation
/// decides it rather than being refused. A call's return is decided by
/// its callee and its arguments, open through an open argument, a callee
/// whose type returns a cell no parameter holds ([`open_return`]), or a
/// callee bound to a lambda with no return type whose body is open or
/// reads an open let (a generalized return, fresh at each call; the
/// captures are typemorph's [`typemorph::open_lets`]); an unannotated let
/// read by name shares its initializer's cell; a block is its last
/// expression; an operator, a negation, a `$`/`?` or a read of a part
/// is open through an operand that is, a constructor through a part, and
/// a `$`/`?` also over a value that is only an error.
pub(crate) fn open_init(
    types: &TypeMap,
    block: &[Expr],
    si: usize,
    value: &Expr,
) -> bool {
    let mut scopes = vec![OpenScope::Block(block, si)];
    open_init_in(types, &mut scopes, value)
}

fn open_init_in<'a>(
    types: &TypeMap,
    scopes: &mut Vec<OpenScope<'a>>,
    value: &'a Expr,
) -> bool {
    if typemorph::open_value(value) {
        return true;
    }
    match &typemorph::unparen(value).kind {
        ExprKind::Apply(ap) => {
            types.open_return(&ap.function)
                || payload_read(&ap.function)
                || ap.args.iter().any(|(_, a)| open_init_in(types, scopes, a))
                || resolve_let(scopes, &ap.function).is_some_and(|(depth, j, d)| {
                    let OpenScope::Block(blk, _) = scopes[depth] else { unreachable!() };
                    match &typemorph::unparen(&d.value).kind {
                        ExprKind::Lambda(l) => {
                            l.rtype.is_none()
                                && (matches!(&l.body, LambdaBody::Expr(b)
                                    if open_body(types, d, b))
                                    || matches!(&d.pattern, StructurePattern::Bind(n)
                                        if typemorph::open_lets(&blk[..=j], Some(types))
                                            .contains_key(n.name.as_str())))
                        }
                        _ => false,
                    }
                })
        }
        ExprKind::Ref { .. } => match resolve_let(scopes, value) {
            Some((depth, j, d)) => {
                if d.typ.is_some() {
                    return false;
                }
                let OpenScope::Block(blk, _) = scopes[depth] else { unreachable!() };
                let mut inner: Vec<OpenScope<'a>> = scopes[..depth]
                    .iter()
                    .map(|s| match s {
                        OpenScope::Block(b, i) => OpenScope::Block(b, *i),
                        OpenScope::Names(ns) => OpenScope::Names(ns.clone()),
                    })
                    .collect();
                inner.push(OpenScope::Block(blk, j));
                open_init_in(types, &mut inner, &d.value)
            }
            None => types.cell(value),
        },
        ExprKind::Block { exprs } => {
            let Some(last) = exprs.last() else { return false };
            scopes.push(OpenScope::Block(exprs, exprs.len() - 1));
            let res = open_init_in(types, scopes, last);
            scopes.pop();
            res
        }
        ExprKind::Constant(_)
        | ExprKind::Lambda(_)
        | ExprKind::TypeCast { .. }
        | ExprKind::StringInterpolate { .. }
        | ExprKind::Not { .. } => false,
        ExprKind::BinOp { op, rhs, .. } if sample(*op) => {
            open_init_in(types, scopes, rhs)
        }
        ExprKind::BinOp { op, lhs, rhs } if arith_or_compare(*op) && !comparison(*op) => {
            open_init_in(types, scopes, lhs) || open_init_in(types, scopes, rhs)
        }
        // a comparison or a logical operator is a bool
        ExprKind::BinOp { .. } => false,
        // a value that is only what the operator takes off is ⊥
        ExprKind::OrNever(x) | ExprKind::Qop { arg: x, .. } => {
            open_init_in(types, scopes, x) || !types.of(x).first().is_some_and(succeeds)
        }
        ExprKind::Neg(x)
        | ExprKind::StructRef { source: x, .. }
        | ExprKind::TupleRef { source: x, .. }
        | ExprKind::ArrayRef { source: x, .. }
        | ExprKind::ArraySlice { source: x, .. }
        | ExprKind::MapRef { source: x, .. } => open_init_in(types, scopes, x),
        ExprKind::Array { args }
        | ExprKind::List { args }
        | ExprKind::Tuple { args }
        | ExprKind::Variant { args, .. } => {
            args.iter().any(|a| open_init_in(types, scopes, a))
        }
        ExprKind::Struct(st) => {
            st.args.iter().any(|(_, a)| open_init_in(types, scopes, a))
        }
        ExprKind::Select(se) => {
            !se.arms.is_empty()
                && se.arms.iter().all(|(p, b)| {
                    let mut bound = Vec::new();
                    p.structure_predicate
                        .with_names(&mut |n| bound.push(n.as_str().into()));
                    scopes.push(OpenScope::Names(bound));
                    let res = open_init_in(types, scopes, b);
                    scopes.pop();
                    res
                })
        }
        _ => types.cell(value),
    }
}

/// Whether a definition's body `b` returns what its uses decide: it is
/// open, or a `let rec`'s every branch is open or calls itself again.
fn open_body(types: &TypeMap, d: &BindExpr, b: &Expr) -> bool {
    let StructurePattern::Bind(n) = &d.pattern else { return false };
    let recurses = |e: &Expr| {
        d.rec
            && matches!(&typemorph::unparen(e).kind, ExprKind::Apply(ap)
                if matches!(&typemorph::unparen(&ap.function).kind,
                    ExprKind::Ref { name } if name.to_string() == *n.name))
    };
    match &typemorph::unparen(b).kind {
        ExprKind::Select(se) => {
            !se.arms.is_empty()
                && se.arms.iter().all(|(_, a)| recurses(a) || open_init(types, &[], 0, a))
        }
        _ => open_init(types, &[], 0, b),
    }
}

/// Whether `f` is a generated module's `unb`, which reads a constructed
/// abstract's payload back at its parameter: the payload only bounds the
/// parameter from below, so the uses decide the result's type.
fn payload_read(f: &Expr) -> bool {
    matches!(&typemorph::unparen(f).kind, ExprKind::Ref { name }
        if netidx_core::path::Path::basename(&name.0) == Some("unb"))
}

/// Whether `x?` or `x$` over a value of `t` may produce: they take off
/// its errors, or its null where it holds no error.
fn succeeds(t: &Type) -> bool {
    fn holds_error(t: &Type) -> bool {
        t.with_deref(|d| match d {
            Some(Type::Error(_)) => true,
            Some(Type::Set(ts)) => ts.iter().any(holds_error),
            Some(Type::Primitive(p)) => p.iter().any(|k| k == Typ::Error),
            _ => false,
        })
    }
    fn left(t: &Type, null: bool) -> bool {
        t.with_deref(|d| match d {
            None | Some(Type::Bottom | Type::Error(_)) => false,
            Some(Type::Set(ts)) => ts.iter().any(|t| left(t, null)),
            Some(Type::Primitive(p)) => {
                p.iter().any(|k| k != Typ::Error && (null || k != Typ::Null))
            }
            Some(_) => true,
        })
    }
    left(t, holds_error(t))
}

/// The last `let` of the name `r` reads among the statements of `block`
/// before `si`, with its index.
fn earlier_let<'a>(
    block: &'a [Expr],
    si: usize,
    r: &Expr,
) -> Option<(usize, &'a BindExpr)> {
    let ExprKind::Ref { name } = &typemorph::unparen(r).kind else { return None };
    let name = name.to_string();
    block[..si.min(block.len())].iter().enumerate().rev().find_map(|(j, s)| match &s.kind {
        ExprKind::Bind(d) if matches!(&d.pattern, StructurePattern::Bind(n) if *n.name == name) => {
            Some((j, &**d))
        }
        _ => None,
    })
}

/// A structure that matches any value: a bind, `_`, or an or-pattern
/// holding one.
fn catches_any(p: &StructurePattern) -> bool {
    match p {
        StructurePattern::Bind(_) | StructurePattern::Ignore => true,
        StructurePattern::Or(alts) => alts.iter().any(catches_any),
        _ => false,
    }
}

/// A comparison holds two operands of one type, so it refuses a widened
/// operand only when the other side cannot take the union too: a
/// literal. The other side may derive from the widened value (`v < v`,
/// a capture of it) or be an open cell the comparison binds.
fn comparison(op: BinOp) -> bool {
    use BinOp::*;
    matches!(op, Eq | Ne | Lt | Gt | Lte | Gte)
}

fn arith_or_compare(op: BinOp) -> bool {
    !matches!(op, BinOp::And | BinOp::Or) && !sample(op)
}

fn sample(op: BinOp) -> bool {
    matches!(op, BinOp::Sample | BinOp::StrictSample | BinOp::BankedSample)
}

/// The preorder indices of a call's arguments, `i` the call's.
fn arg_indices(i: usize, sizes: &[usize], n: usize) -> Vec<usize> {
    let mut idx = i + 1 + sizes[i + 1];
    let mut out = Vec::with_capacity(n);
    for _ in 0..n {
        out.push(idx);
        idx += sizes[idx];
    }
    out
}

/// The uses of `f` its binding at statement `si` reaches in the
/// statements after it, up to a rebinding: the calls, and the references
/// (a call's callee among them) with the statement each is in, by
/// preorder index.
fn reached_uses(
    stmts: &[(usize, usize, &Expr)],
    si: usize,
    f: &str,
) -> (Vec<usize>, Vec<(usize, usize)>) {
    let (mut calls, mut refs) = (Vec::new(), Vec::new());
    for &(k, at, later) in stmts.iter().skip(si + 1) {
        let mut idx = at;
        let mut here = Vec::new();
        uses_reached(later, f, true, &mut idx, &mut calls, &mut here);
        refs.extend(here.into_iter().map(|r| (r, k)));
        if typemorph::binds_after(later, f) {
            break;
        }
    }
    (calls, refs)
}

/// [`reached_uses`] of `f` and of every name an unannotated `let g = f`
/// forwards it under, transitively (once `f` is not generalized an alias
/// shares its cells), in preorder; and the names it travels under.
fn forwarded_uses<'a>(
    stmts: &[(usize, usize, &'a Expr)],
    si: usize,
    f: &'a str,
) -> (Vec<usize>, Vec<(usize, usize)>, Vec<&'a str>) {
    let (mut calls, mut refs, mut names) = (Vec::new(), Vec::new(), Vec::new());
    let mut todo = vec![(si, f)];
    while let Some((si, f)) = todo.pop() {
        names.push(f);
        let (c, r) = reached_uses(stmts, si, f);
        for &(_, k) in &r {
            let st: &'a Expr = stmts[k].2;
            if let ExprKind::Bind(b) = &st.kind
                && let (StructurePattern::Bind(g), None, false) =
                    (&b.pattern, &b.typ, b.rec)
                && matches!(&typemorph::unparen(&b.value).kind,
                    ExprKind::Ref { name } if name.to_string() == f)
            {
                todo.push((k, g.as_str()));
            }
        }
        calls.extend(c);
        refs.extend(r);
    }
    calls.sort_unstable();
    refs.sort_unstable();
    (calls, refs, names)
}

/// Each argument of `ap` with its preorder index (`i` is the call's)
/// and the parameter of `ft` it meets.
fn paired<'a, 'b>(
    ft: &'a FnType,
    ap: &'b ApplyExpr,
    i: usize,
    sizes: &[usize],
) -> Vec<(usize, &'b Expr, Option<&'a FnArgType>)> {
    let mut positional = ft.args.iter().filter(|a| a.is_positional());
    ap.args
        .iter()
        .zip(arg_indices(i, sizes, ap.args.len()))
        .map(|((label, arg), at)| {
            let param = match label {
                Some(l) => ft.args.iter().find(|a| a.label() == Some(l)),
                None => positional.next(),
            };
            (at, arg, param)
        })
        .collect()
}

/// `0..n` in an order that spreads its first picks over the range (the
/// bit-reversal permutation): a family takes its first `cap` sites, and
/// in preorder they cluster at a long subject's start.
fn spread(n: usize) -> impl Iterator<Item = usize> {
    let bits = usize::BITS - n.saturating_sub(1).leading_zeros();
    (0..(1usize << bits))
        .map(
            move |k| if bits == 0 { k } else { k.reverse_bits() >> (usize::BITS - bits) },
        )
        .filter(move |k| *k < n)
}

/// A call's callee type, when the map shows a function.
fn callee_type(
    types: &TypeMap,
    ap: &graphix_compiler::expr::ApplyExpr,
) -> Option<graphix_compiler::Gc<FnType>> {
    types.of(&ap.function).first().and_then(|t| {
        t.with_deref(|d| match d {
            Some(Type::Fn(ft)) => Some(ft.clone()),
            _ => None,
        })
    })
}

fn call(function: Arc<Expr>, args: Vec<(Option<ArcStr>, Expr)>) -> Expr {
    ExprKind::Apply(ApplyExpr { args: Arc::from_iter(args), function }).to_expr_nopos()
}

/// A first statement that fixes one of a lambda's declared variables,
/// as its value and annotation: `x + 1` for a parameter `x: 'a`, or
/// under `RigidProbe::Bottom` `x` annotated `_`, or under
/// `RigidProbe::Needs` `x + x` where the header bounds `'a` by `Any`, a
/// predicate that does not say `Number`; `f(1)` for a parameter `f:
/// fn(x: 'a) -> ..` whose `'a` is not its own quantifier.
fn rigid_probe(l: &LambdaExpr, mode: RigidProbe) -> Option<(Expr, Option<Type>)> {
    let one = || ExprKind::Constant(netidx_value::Value::I64(1)).to_expr_nopos();
    let name_ref = |x: &Name| {
        Arc::new(ExprKind::Ref { name: ModPath::from([x.name.as_str()]) }.to_expr_nopos())
    };
    l.args.iter().filter(|a| !a.kind.is_labeled()).find_map(|a| {
        let StructurePattern::Bind(x) = &a.pattern else { return None };
        match a.constraint.as_ref()? {
            Type::TVar(tv) if mode == RigidProbe::Needs => {
                let any = l
                    .constraints
                    .iter()
                    .find(|(c, _)| c.name == tv.name)
                    .is_none_or(|(_, b)| matches!(b, Type::Any));
                any.then(|| {
                    (
                        ExprKind::BinOp {
                            op: BinOp::Add,
                            lhs: name_ref(x),
                            rhs: name_ref(x),
                        }
                        .to_expr_nopos(),
                        None,
                    )
                })
            }
            Type::TVar(_) if mode == RigidProbe::Bottom => {
                Some(((*name_ref(x)).clone(), Some(Type::Bottom)))
            }
            Type::TVar(_) => Some((
                ExprKind::BinOp {
                    op: BinOp::Add,
                    lhs: name_ref(x),
                    rhs: Arc::new(one()),
                }
                .to_expr_nopos(),
                None,
            )),
            Type::Fn(ft)
                if ft.vargs.is_none()
                    && ft.args.len() == 1
                    && ft.args[0].is_positional()
                    && matches!(&ft.args[0].typ, Type::TVar(tv)
                        if !ft.quantifiers.contains(&tv.name)) =>
            {
                Some((call(name_ref(x), vec![(None, one())]), None))
            }
            _ => None,
        }
    })
}

/// What [`rigid_probe`] does to a declared variable.
#[derive(Clone, Copy, PartialEq, Eq)]
enum RigidProbe {
    Added,
    Bottom,
    Needs,
}

/// Family 2. A lambda with a parameter over a declared variable `'a`
/// gets a first statement fixing `'a` to `i64` or to `_`, or asking more
/// of one bounded `Any` or written bare than that says ([`rigid_probe`],
/// in turn): a def's declared variables are rigid in its body, so `'a`
/// can become neither, and its body adds no bound to it. Right site: the
/// definition.
fn rigid_var(root: &Expr, cap: usize, out: &mut Vec<RejectProbe>) {
    with_first_statement(root, cap, Family::RigidVar, out, |l, taken| {
        rigid_probe(
            l,
            match taken % 3 {
                0 => RigidProbe::Added,
                1 => RigidProbe::Bottom,
                _ => RigidProbe::Needs,
            },
        )
    })
}

/// Each top-level `let` of a lambda `probe` gives a first statement for
/// (its value and annotation, bound to `tm__0`), as a `family` mutant,
/// up to `cap`; `probe` is told how many were taken.
fn with_first_statement(
    root: &Expr,
    cap: usize,
    family: Family,
    out: &mut Vec<RejectProbe>,
    probe: impl Fn(&LambdaExpr, usize) -> Option<(Expr, Option<Type>)>,
) {
    let sizes = mutate::sizes(root);
    let stmts = mutate::top_statements(root, &sizes);
    let mut taken = 0usize;
    for k in spread(stmts.len()) {
        let (si, at, stmt) = stmts[k];
        if taken >= cap {
            break;
        }
        let ExprKind::Bind(b) = &stmt.kind else { continue };
        let ExprKind::Lambda(l) = &b.value.kind else { continue };
        let LambdaBody::Expr(body) = &l.body else { continue };
        let Some((test, typ)) = probe(l, taken) else { continue };
        let body = ExprKind::Block {
            exprs: Arc::from_iter([
                ExprKind::Bind(Arc::new(BindExpr {
                    rec: false,
                    pattern: StructurePattern::Bind(Name::from("tm__0")),
                    typ,
                    value: test,
                }))
                .to_expr_nopos(),
                body.clone(),
            ]),
        }
        .to_expr_nopos();
        let lambda = ExprKind::Lambda(Arc::new(LambdaExpr {
            body: LambdaBody::Expr(body),
            ..(**l).clone()
        }))
        .to_expr_nopos();
        let cand = mutate::replace(root, at + 1, &lambda);
        out.extend(finish(family, at, &cand, |back, _| {
            vec![nth_stmt(back, si).and_then(span)]
        }));
        taken += 1;
    }
}

/// Family 3. A call whose callee declares a positional parameter over a
/// variable its header bounds by a class of primitives (`'a: Number`),
/// the argument there a concrete primitive, gets that argument replaced
/// by a literal the bound does not hold: a variable is within its bound
/// at every call, however its arguments widen it. Where two parameters
/// are of one such variable the second is replaced, the first then giving
/// the variable a type. A call where another argument of the variable has
/// a type its uses decide (`open_init`) is skipped. Right site: the call.
fn shared_var(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let sizes = mutate::sizes(root);
    let block: &[Expr] = match &root.kind {
        ExprKind::Block { exprs } => exprs,
        _ => &[],
    };
    let stmts = mutate::top_statements(root, &sizes);
    let mut taken = 0usize;
    for i in spread(pre.len()) {
        if taken >= cap {
            break;
        }
        let e = &pre[i];
        let ExprKind::Apply(ap) = &e.kind else { continue };
        if ap.args.iter().any(|(l, _)| l.is_some()) {
            continue;
        }
        let Some(ft) = types.declared(&ap.function) else { continue };
        let params: Vec<&Type> =
            ft.args.iter().filter(|a| a.is_positional()).map(|a| &a.typ).collect();
        if params.len() != ap.args.len() {
            continue;
        }
        // A call inside the callee's own `let rec` definition can alter or
        // bypass an inferred parameter bound when an argument is replaced;
        // only a header-declared bound holds independently of the body.
        let self_rec = match &typemorph::unparen(&ap.function).kind {
            ExprKind::Ref { name } => {
                let cname = name.to_string();
                (0..i).any(|j| {
                    i < j + sizes[j]
                        && matches!(&pre[j].kind, ExprKind::Bind(b) if b.rec)
                        && typemorph::binds(&pre[j], &cname)
                })
            }
            _ => false,
        };
        let same = |a: &Type, b: &Type| matches!((a, b), (Type::TVar(x), Type::TVar(y)) if x.same_cell(y));
        let bound = |t: &Type| match t {
            Type::TVar(tv) if !tv.is_bound() => {
                let bounds = if self_rec { tv.cell_declared() } else { tv.cell_above() };
                bounds.iter().find(|c| primitive_class(c)).cloned()
            }
            _ => None,
        };
        let bounded = |k: &usize| bound(params[*k]).is_some();
        let second = (0..params.len()).find_map(|a| {
            ((a + 1)..params.len()).find(|b| same(params[a], params[*b]) && bounded(b))
        });
        let Some(replaced) = second.or_else(|| (0..params.len()).find(bounded)) else {
            continue;
        };
        let si = stmts
            .iter()
            .find(|(_, at, _)| (*at..*at + sizes[*at]).contains(&i))
            .map_or(0, |(si, ..)| *si);
        // every other argument of the variable must be decided
        let decided = (0..params.len())
            .filter(|c| *c != replaced && same(params[replaced], params[*c]))
            .all(|c| {
                let arg = &ap.args[c].1;
                !open_init(types, block, si, arg)
                    && types.of(arg).first().is_some_and(|t| concrete(t))
            });
        if !decided {
            continue;
        }
        let u = match bound(params[replaced]) {
            Some(b @ Type::Primitive(_)) => match disjoint_literal(&b) {
                Some(u) => u,
                None => continue,
            },
            _ => ExprKind::Constant(netidx_value::Value::String(ArcStr::from("tm")))
                .to_expr_nopos(),
        };
        let at = arg_indices(i, &sizes, ap.args.len())[replaced];
        let cand = mutate::replace(root, at, &u);
        out.extend(finish(Family::SharedVar, i, &cand, |_, pre| {
            vec![pre.get(i).and_then(span)]
        }));
        taken += 1;
    }
}

/// Whether an argument of the call is no value: such a call is never
/// made, and a seq, which gathers a call's arguments into one value and
/// selects over it, checks nothing of the others.
fn never_made(types: &TypeMap, ap: &ApplyExpr) -> bool {
    ap.args.iter().any(|(_, a)| {
        matches!(typemorph::unparen(a).kind, ExprKind::Never { .. })
            || types.of(a).first().is_some_and(|t| matches!(t, Type::Bottom))
    })
}

/// Family 8. A call argument whose parameter is `'a: Function` (a builtin
/// that wraps a function) replaced by a literal, or by a function with a
/// defaulted label: the bound admits only a function type a generated call
/// passes every argument of (`Type::function_holds`). Right site: the call,
/// one that is made ([`never_made`]).
fn function_bound(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let bounded = |t: &Type| match t {
        Type::TVar(tv) => {
            tv.cell_above().iter().any(|c| matches!(c, Type::Bound(Bound::Function)))
        }
        _ => false,
    };
    let sizes = mutate::sizes(root);
    let mut taken = 0usize;
    for i in spread(pre.len()) {
        if taken >= cap {
            break;
        }
        let e = &pre[i];
        let ExprKind::Apply(ap) = &e.kind else { continue };
        if never_made(types, ap) {
            continue;
        }
        let ft = types.declared(&ap.function).or_else(|| callee_type(types, ap));
        let Some(ft) = ft else { continue };
        let found = paired(&ft, ap, i, &sizes).into_iter().find(|(_, arg, param)| {
            !typemorph::leaks_binds(arg) && param.is_some_and(|p| bounded(&p.typ))
        });
        let Some((at, _, _)) = found else { continue };
        let lit = ExprKind::Constant(netidx_value::Value::I64(1)).to_expr_nopos();
        let defaulted = parser::parse_one("|#d: i64 = 0| d").expect("a lambda");
        for arg in [lit, defaulted] {
            let cand = mutate::replace(root, at, &arg);
            out.extend(finish(Family::FunctionBound, i, &cand, |_, pre| {
                vec![pre.get(i).and_then(span)]
            }));
        }
        taken += 1;
    }
}

/// Family 7. At a call whose callee's labels the map shows: a label the
/// callee lacks, or a required label dropped (the call must name every
/// required label and no other). And a labeled lambda passed as a value
/// where the expected function type omits a defaulted label or keeps it
/// optional loses the default: the value then requires what the expected
/// type lets a caller omit (`fntyp.rs::align`). The expected type is one
/// the callee declares: a parameter typed by a variable, or by nothing,
/// takes the argument's own type and expects nothing of it. Right site:
/// the call, or for the default, the definition and every statement
/// using the lambda.
fn labels(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let sizes = mutate::sizes(root);
    let (mut unknown, mut dropped) = (0usize, 0usize);
    for i in spread(pre.len()) {
        let e = &pre[i];
        let ExprKind::Apply(ap) = &e.kind else { continue };
        let Some(ft) = callee_type(types, ap) else { continue };
        if !ft.args.iter().any(|a| a.label().is_some()) {
            continue;
        }
        if unknown < cap {
            let mut args = ap.args.to_vec();
            let lit = ExprKind::Constant(netidx_value::Value::I64(1)).to_expr_nopos();
            args.insert(0, (Some(ArcStr::from("tm__0")), lit));
            let cand = mutate::replace(root, i, &call(ap.function.clone(), args));
            out.extend(finish(Family::LabelUnknown, i, &cand, |_, pre| {
                vec![pre.get(i).and_then(span)]
            }));
            unknown += 1;
        }
        // an argument that binds outward takes a name the rest reads
        let required = ap.args.iter().position(|(l, e)| {
            !typemorph::leaks_binds(e)
                && l.as_ref().is_some_and(|l| {
                    ft.args.iter().any(|a| a.label() == Some(l) && !a.has_default())
                })
        });
        if dropped < cap
            && let Some(j) = required
        {
            let mut args = ap.args.to_vec();
            args.remove(j);
            let cand = mutate::replace(root, i, &call(ap.function.clone(), args));
            out.extend(finish(Family::LabelMissing, i, &cand, |_, pre| {
                vec![pre.get(i).and_then(span)]
            }));
            dropped += 1;
        }
    }
    labels_default(root, pre, types, &sizes, cap, out);
}

/// The default half of family 7 (see [`labels`]).
fn labels_default(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    sizes: &[usize],
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let stmts = mutate::top_statements(root, sizes);
    let mut taken = 0usize;
    for k in spread(stmts.len()) {
        let (si, at, stmt) = stmts[k];
        if taken >= cap {
            break;
        }
        let ExprKind::Bind(b) = &stmt.kind else { continue };
        let (StructurePattern::Bind(f), ExprKind::Lambda(l)) =
            (&b.pattern, &b.value.kind)
        else {
            continue;
        };
        let (_, refs, _) = forwarded_uses(&stmts, si, f);
        // a value use of `f` as an argument, and the parameter it meets
        let expected = pre.iter().enumerate().find_map(|(i, n)| {
            let ExprKind::Apply(ap) = &n.kind else { return None };
            // a callee whose type its uses decided (`let g = never()`) has
            // the parameter this very call gave it
            if types.cell(&ap.function) {
                return None;
            }
            let ft = callee_type(types, ap)?;
            // the callee declares a function type there: a variable or an
            // untyped parameter takes the argument's own type, and expects
            // nothing of it
            let declared = types.declared(&ap.function)?;
            let written = |p: &FnArgType| {
                let k = ft.args.iter().position(|a| std::ptr::eq(a, p))?;
                let t = &declared.args.get(k)?.typ;
                t.with_deref(|d| matches!(d, Some(Type::Fn(_)))).then_some(())
            };
            paired(&ft, ap, i, sizes).into_iter().find_map(|(ix, _, param)| {
                refs.iter().any(|(r, _)| *r == ix).then(|| {
                    param.filter(|p| written(p).is_some()).map(|p| p.typ.clone())
                })?
            })
        });
        let Some(expected) = expected else { continue };
        let expected = expected.with_deref(|d| match d {
            Some(Type::Fn(ft)) => Some(ft.clone()),
            _ => None,
        });
        let Some(expected) = expected else { continue };
        // a defaulted label the expected type omits or keeps optional
        let Some(k) = l.args.iter().position(|a| {
            matches!((&a.kind, &a.pattern), (ArgKind::Defaulted(_), StructurePattern::Bind(n))
                if expected.args.iter().find(|e| e.label().map(|x| &**x) == Some(n.name.as_str()))
                    .is_none_or(|e| e.has_default()))
        }) else {
            continue;
        };
        let mut args = l.args.to_vec();
        args[k].kind = ArgKind::Labeled;
        let lambda = ExprKind::Lambda(Arc::new(LambdaExpr {
            args: Arc::from_iter(args),
            ..(**l).clone()
        }))
        .to_expr_nopos();
        let cand = mutate::replace(root, at + 1, &lambda);
        let sites = affected_stmts(block, si, &f.name);
        out.extend(finish(Family::LabelDefault, at, &cand, |back, _| {
            sites.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
        }));
        taken += 1;
    }
}

/// Family 4. A value directly under a rigid consumer is widened by a
/// literal of a type its own does not relate to: an arithmetic operand
/// or a comparison operand opposite a literal (exactly one type, each
/// containing the other), a field read's source (a union with a non-struct is refused), or an
/// argument whose parameter is concretely typed (containment) and not
/// inferred, by a literal outside the parameter's type.
fn widen_consumer(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    modules: &[&str],
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let sizes = mutate::sizes(root);
    let block: &[Expr] = match &root.kind {
        ExprKind::Block { exprs } => exprs,
        _ => &[],
    };
    // A callee's parameter may be a cell shared with the environment
    // (`|y| z <- y` over `let z = never()`), which a call widens rather
    // than refuses. A call is a consumer only through a package's module
    // path (never the subject's own modules), a builtin the body does not
    // rebind, or a let-bound lambda literal whose every parameter is
    // annotated with no type variable (a call widens a variable too); any
    // other name the body binds, by any form, may be such a lambda (an
    // alias, a destructured element, an import).
    let mut untyped: AHashSet<&str> = AHashSet::default();
    let mut binds_any = false;
    for e in pre {
        if let ExprKind::Bind(b) = &e.kind
            && let StructurePattern::Bind(_) = &b.pattern
            && let ExprKind::Lambda(l) = &typemorph::unparen(&b.value).kind
            && l.args.iter().all(|a| a.constraint.as_ref().is_some_and(Type::tvar_free))
        {
            continue;
        }
        typemorph::each_bound(e, &mut |n| match n {
            Some(n) => {
                untyped.insert(n);
            }
            None => binds_any = true,
        });
    }
    let consumer_callee = |f: &Expr| match &typemorph::unparen(f).kind {
        ExprKind::Ref { name } => {
            let name = name.to_string();
            match name.split_once("::") {
                Some((m, _)) => !modules.contains(&m),
                None => !binds_any && !untyped.contains(name.as_str()),
            }
        }
        _ => false,
    };
    let mut taken = 0usize;
    for i in spread(pre.len()) {
        if taken >= cap {
            break;
        }
        let e = &pre[i];
        // the consumer's own type, where it is wider than the value's (a
        // parameter): the widening literal must lie outside it
        let mut beside: Vec<usize> = Vec::new();
        let target: Option<(usize, &Expr, Option<Type>)> = match &e.kind {
            // a comparison is no consumer: the widened operand's type
            // holds the other's
            ExprKind::BinOp { op, lhs, rhs }
                if arith_or_compare(*op) && !comparison(*op) =>
            {
                // the operands are one type: the other's written binding
                // meets the literal's too
                beside = written_readers(block, rhs);
                Some((i + 1, &**lhs, None))
            }
            ExprKind::StructRef { source, .. } => {
                let is_struct = types.of(source).first().is_some_and(|t| {
                    t.with_deref(|d| matches!(d, Some(Type::Struct(_))))
                });
                is_struct.then(|| (i + 1, &**source, None))
            }
            // a callee whose type its uses decided (a monomorphic value's
            // cell) has the parameter this very call gave it
            ExprKind::Apply(ap) if types.cell(&ap.function) => None,
            ExprKind::Apply(ap) if !consumer_callee(&ap.function) => None,
            ExprKind::Apply(ap) if never_made(types, ap) => None,
            ExprKind::Apply(ap) => {
                // the first argument whose parameter is declared a concrete
                // primitive: one over a variable widens with its argument
                let ft = types.declared(&ap.function).or_else(|| callee_type(types, ap));
                let Some(ft) = ft else { continue };
                paired(&ft, ap, i, &sizes).into_iter().find_map(|(at, arg, param)| {
                    let p = param?;
                    (concrete(&p.typ)
                        && p.typ.with_deref(|d| matches!(d, Some(Type::Primitive(_)))))
                    .then(|| (at, arg, Some(p.typ.clone())))
                })
            }
            _ => None,
        };
        let Some((at, value, consumer)) = target else { continue };
        if typemorph::leaks_binds(value) {
            continue;
        }
        let Some(t) = types.of(value).first() else { continue };
        if !concrete(t) {
            continue;
        }
        let Some(u) = disjoint_literal(consumer.as_ref().unwrap_or(t)) else { continue };
        let cand = mutate::replace(root, at, &widen(value, u));
        // the consumer keeps its index: what changed comes after it
        out.extend(finish(Family::WidenConsumer, i, &cand, |back, pre| {
            let beside = beside.iter().map(|k| nth_stmt(back, *k).and_then(span));
            [pre.get(i).and_then(span)].into_iter().chain(beside).collect()
        }));
        taken += 1;
    }
}

/// Family 6. An unannotated `let v = e` over a primitive, where a later
/// use pins `v` by a literal (`v + 1`, `v == 1`), gets an initializer of
/// a type `e`'s does not relate to: the use then conflicts. Where the
/// use is arithmetic it gets a writer of such a type too: the write
/// widens `v` to hold both, and arithmetic takes one numeric type (a
/// comparison takes the wider `v`).
fn retype(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let sizes = mutate::sizes(root);
    let stmts = mutate::top_statements(root, &sizes);
    let mut taken = 0usize;
    for k in spread(stmts.len()) {
        let (si, at, stmt) = stmts[k];
        if taken >= cap {
            break;
        }
        let ExprKind::Bind(b) = &stmt.kind else { continue };
        let (StructurePattern::Bind(v), None, false) = (&b.pattern, &b.typ, b.rec) else {
            continue;
        };
        // a let over ⊥ (its type a cell the first use decides) takes a
        // writer's type rather than refusing it
        if matches!(b.value.kind, ExprKind::Lambda(_))
            || open_init(types, block, si, &b.value)
        {
            continue;
        }
        let Some(t) = types.of(&b.value).first() else { continue };
        if !concrete(t) || !t.with_deref(|d| matches!(d, Some(Type::Primitive(_)))) {
            continue;
        }
        let Some(u) = disjoint_literal(t) else { continue };
        let (_, refs) = reached_uses(&stmts, si, v);
        let pinned = pre.iter().enumerate().find_map(|(j, n)| {
            let ExprKind::BinOp { op, lhs, rhs } = &n.kind else { return None };
            let op = *op;
            let is_v = |e: &Expr| matches!(&e.kind, ExprKind::Ref { name } if name.to_string() == **v);
            let lit = |e: &Expr| matches!(e.kind, ExprKind::Constant(_));
            let use_at = match (is_v(lhs), is_v(rhs)) {
                (true, false) if lit(rhs) => j + 1,
                (false, true) if lit(lhs) => j + 1 + sizes[j + 1],
                _ => return None,
            };
            (arith_or_compare(op) && refs.iter().any(|(r, _)| *r == use_at))
                .then_some((j, op))
        });
        let Some((j, op)) = pinned else { continue };
        // a write widens `v` to hold the new initializer too, and a
        // comparison takes the wider `v`
        if comparison(op) && writes(&block[si + 1..], v) {
            continue;
        }
        let mut emitted = false;
        // a writer right after the let
        if !comparison(op) {
            let write = ExprKind::Connect {
                name: ModPath::from([v.name.as_str()]),
                at: WrittenAt::NOWHERE,
                value: Arc::new(u.clone()),
                deref: false,
            }
            .to_expr_nopos();
            let mut with_writer: Vec<Expr> = block.to_vec();
            with_writer.insert(si + 1, write);
            let sites = affected_stmts(&with_writer, si, v);
            let cand =
                ExprKind::Block { exprs: Arc::from_iter(with_writer) }.to_expr_nopos();
            out.extend(finish(Family::Retype, at, &cand, |back, _| {
                sites.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
            }));
            emitted = true;
        }
        // Replacing `b.value` drops any type-pinning use it made of an
        // earlier open binding, letting that binding fail before `v`'s use.
        let open_before = typemorph::open_lets(&block[..si], Some(types));
        let drops_open = typemorph::leaks_binds(&b.value)
            || typemorph::stmt_names(&b.value)
                .refs
                .iter()
                .any(|r| open_before.contains_key(r));
        if !drops_open {
            // the initializer retyped
            let cand = mutate::replace(root, at + 1, &u);
            let sites = affected_stmts(block, si, v);
            out.extend(finish(Family::Retype, j, &cand, |back, _| {
                sites.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
            }));
            emitted = true;
        }
        if emitted {
            taken += 1;
        }
    }
}

/// Whether a statement of `stmts` writes `v`: a connect to it, or a `&mut`
/// of it.
pub(crate) fn writes(stmts: &[Expr], v: &str) -> bool {
    let is_v =
        |e: &Expr| matches!(&e.kind, ExprKind::Ref { name } if name.to_string() == v);
    stmts.iter().any(|s| {
        s.fold(false, &mut |m, n| {
            m || match &n.kind {
                ExprKind::Connect { name, deref: false, .. } => name.to_string() == v,
                ExprKind::ByRef(Mutability::Mut, x) => is_v(x),
                _ => false,
            }
        })
    })
}

/// The statement `si` (a `let v = ..`) and every later one that reads or
/// writes `v` (until a statement binds the name to a value not built from
/// it; one that may, a module, hides nothing for sure), a `let` built
/// from it, or what
/// a connect anywhere in such a statement relates to it (its target, and a
/// cell it reads, which the connect decides): a change to `v`'s type meets
/// all of them, and the checker reports whichever it reaches first.
fn affected_stmts(stmts: &[Expr], si: usize, v: &str) -> Vec<usize> {
    let mut affected: Vec<CompactString> = vec![v.into()];
    let mut sites = vec![si];
    for (k, later) in stmts.iter().enumerate().skip(si + 1) {
        let mentions = later.fold(false, &mut |m, n| {
            m || matches!(&n.kind, ExprKind::Ref { name } | ExprKind::Connect { name, .. }
                if affected.iter().any(|a| name.to_string() == **a))
        });
        // a let or a use binds for the statements after it (a lambda's
        // parameter and an arm's name bind inside their own expression):
        // a name it binds to a value not built from these is another's
        if !mentions && matches!(later.kind, ExprKind::Bind(_) | ExprKind::Use { .. }) {
            typemorph::each_bound(later, &mut |b| {
                if let Some(b) = b {
                    affected.retain(|a| **a != *b)
                }
            });
            if affected.is_empty() {
                break;
            }
        }
        if mentions {
            sites.push(k);
            if let ExprKind::Bind(lb) = &later.kind {
                lb.pattern.with_names(&mut |n| affected.push(n.as_str().into()))
            }
            // a connect anywhere in the statement (an `on` block's, an arm's)
            let mut related: Vec<CompactString> = Vec::new();
            later.fold((), &mut |(), n| {
                let ExprKind::Connect { name, value, .. } = &n.kind else { return };
                let mut names: Vec<CompactString> = vec![name.to_string().into()];
                value.fold((), &mut |(), n| {
                    if let ExprKind::Ref { name } = &n.kind {
                        names.push(name.to_string().into())
                    }
                });
                if names.iter().any(|n| affected.contains(n)) {
                    related.extend(names)
                }
            });
            affected.extend(related)
        }
    }
    sites
}

/// The statements of `block` that name a binding something writes (a
/// connect's target, a `&mut`'s referent) which `e` reads. Such a binding
/// is one cell: a type that meets it in `e` reaches every statement that
/// reads it, and the checker reports whichever refuses first.
fn written_readers(block: &[Expr], e: &Expr) -> Vec<usize> {
    let read = |n: &Expr| match &n.kind {
        ExprKind::Ref { name } => Some(name.to_string()),
        _ => None,
    };
    let mut written: Vec<String> = Vec::new();
    for s in block {
        s.fold((), &mut |(), n| match &n.kind {
            ExprKind::Connect { name, .. } => written.push(name.to_string()),
            ExprKind::ByRef(Mutability::Mut, x) => written.extend(read(x)),
            _ => (),
        })
    }
    let reads = e.fold(Vec::new(), &mut |mut names: Vec<String>, n| {
        names.extend(read(n).filter(|x| written.contains(x)));
        names
    });
    let names = |s: &Expr| {
        s.fold(false, &mut |m, n| {
            m || read(n).is_some_and(|x| reads.contains(&x))
                || matches!(&n.kind, ExprKind::Connect { name, .. }
                    if reads.contains(&name.to_string()))
        })
    };
    (0..block.len()).filter(|k| names(&block[*k])).collect()
}

/// Family 4 through a `let` (the hop, its own id): an unannotated `let w = e` over a
/// concrete type whose variable a reached use puts directly under an
/// arithmetic operator or a field read gets `e` widened.
/// An unannotated `let` takes its initializer's type, so `w` carries the
/// union to the consumer. Right site: the let and every statement `w`'s
/// new type meets.
fn widen_through_let(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let sizes = mutate::sizes(root);
    let stmts = mutate::top_statements(root, &sizes);
    let mut taken = 0usize;
    for k in spread(stmts.len()) {
        let (si, at, stmt) = stmts[k];
        if taken >= cap {
            break;
        }
        let ExprKind::Bind(b) = &stmt.kind else { continue };
        let (StructurePattern::Bind(w), None, false) = (&b.pattern, &b.typ, b.rec) else {
            continue;
        };
        if matches!(b.value.kind, ExprKind::Lambda(_))
            || open_init(types, block, si, &b.value)
        {
            continue;
        }
        let Some(t) = types.of(&b.value).first() else { continue };
        if !concrete(t) {
            continue;
        }
        let Some(u) = disjoint_literal(t) else { continue };
        let (_, refs) = reached_uses(&stmts, si, w);
        let refs: Vec<usize> = refs.into_iter().map(|(r, _)| r).collect();
        let struct_t = t.with_deref(|d| matches!(d, Some(Type::Struct(_))));
        let consumed = pre.iter().enumerate().any(|(j, n)| match &n.kind {
            ExprKind::BinOp { op, .. } if arith_or_compare(*op) && !comparison(*op) => {
                refs.contains(&(j + 1)) || refs.contains(&(j + 1 + sizes[j + 1]))
            }
            ExprKind::StructRef { .. } => struct_t && refs.contains(&(j + 1)),
            _ => false,
        });
        if !consumed {
            continue;
        }
        if typemorph::leaks_binds(&b.value) {
            continue;
        }
        let cand = mutate::replace(root, at + 1, &widen(&b.value, u));
        let mut sites = affected_stmts(block, si, w);
        let beside: Vec<usize> =
            sites.iter().flat_map(|k| written_readers(block, &block[*k])).collect();
        sites.extend(beside);
        sites.sort_unstable();
        sites.dedup();
        out.extend(finish(Family::WidenHop, at, &cand, |back, _| {
            sites.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
        }));
        taken += 1;
    }
}

/// Family 1. A generalized lambda (`let f = |..| ..`) used at two uses
/// whose instances take different primitive first parameters is routed
/// through a binding something writes, `let f = { let tm__0 = |..| ..; let
/// tm__1 = &mut tm__0; tm__0 }`: a written binding is one instance, which
/// `f` forwards, so the two uses meet in it and cannot both hold; an alias
/// `let g = f` forwards the binding, and its value uses are among them.
fn mono_reuse(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let sizes = mutate::sizes(root);
    let stmts = mutate::top_statements(root, &sizes);
    let mut taken = 0usize;
    for k in spread(stmts.len()) {
        let (si, at, stmt) = stmts[k];
        if taken >= cap {
            break;
        }
        let ExprKind::Bind(b) = &stmt.kind else { continue };
        let (StructurePattern::Bind(f), ExprKind::Lambda(l), false) =
            (&b.pattern, &b.value.kind, b.rec)
        else {
            continue;
        };
        // in a written binding an unannotated parameter or return is a cell
        // outside the definition, so meeting a declared variable is its
        // escape, refused first
        if !l.constraints.is_empty()
            && (l.rtype.is_none() || l.args.iter().any(|a| a.constraint.is_none()))
        {
            continue;
        }
        // the first parameter narrowed to one type is its declared variable
        // no more: a body that asks it to be one type with whatever else
        // holds the variable is then refused, at the definition
        let positional = |a: &&Arg| matches!(a.kind, ArgKind::Positional);
        let first = l.args.iter().find(positional).and_then(|a| a.constraint.as_ref());
        let shared = l.constraints.iter().any(|(tv, _)| {
            let named = |t: &Type| names(t, &tv.name);
            first.is_some_and(named)
                && l.args
                    .iter()
                    .filter_map(|a| a.constraint.as_ref())
                    .chain(&l.rtype)
                    .filter(|t| named(t))
                    .count()
                    > 1
        });
        if shared {
            continue;
        }
        let (calls, values, _) = forwarded_uses(&stmts, si, f);
        // a call's argument types its parameter only where the definition
        // left the parameter open
        let open_param = types.of(&b.value).first().is_some_and(|t| {
            t.with_deref(|d| match d {
                Some(Type::Fn(ft)) => {
                    ft.args.iter().find(|a| a.is_positional()).is_some_and(
                        |a| matches!(&a.typ, Type::TVar(tv) if !tv.is_bound()),
                    )
                }
                _ => false,
            })
        });
        // a use's first parameter: a value's from its type, a call's (its
        // callee's reference sits right after it in preorder) from its
        // first positional argument
        let uses: Vec<(Type, usize)> = values
            .iter()
            .filter_map(|(r, j)| {
                // a call holding an open cell (`f(n)` over `let n = never()`,
                // `array::map(xs, f)` over `let xs = []`) gives that cell the
                // instance's type, so the refusal can land at a later reader
                let enclosing_open = (0..*r).any(|i| {
                    i + sizes[i] > *r
                        && matches!(&pre[i].kind, ExprKind::Apply(ap)
                            if ap.args.iter().any(|(_, a)| open_init(types, block, *j, a)))
                });
                if enclosing_open {
                    return None;
                }
                let first = match calls.iter().find(|c| *c + 1 == *r) {
                    None => types.of(&pre[*r]).first().and_then(first_param)?,
                    Some(_) if !open_param => return None,
                    Some(c) => match &pre[*c].kind {
                        ExprKind::Apply(ap) => ap
                            .args
                            .iter()
                            .find(|(label, _)| label.is_none())
                            .and_then(|(_, a)| types.of(a).first().cloned())?,
                        _ => return None,
                    },
                };
                // a read nothing passes a value through (a plain alias's)
                // decides nothing of the parameter
                let unused = first.with_deref(|d| matches!(d, Some(Type::Bottom)));
                (!unused).then_some((first, *j))
            })
            .collect();
        // a decided type of many values may be the one the others fit
        if uses.iter().any(|(t, _)| concrete(t) && primitive(t).is_none()) {
            continue;
        }
        let firsts: Vec<(Typ, usize)> =
            uses.iter().filter_map(|(t, j)| Some((primitive(t)?, *j))).collect();
        let Some((ta, _)) = firsts
            .iter()
            .enumerate()
            .find_map(|(n, a)| firsts[n + 1..].iter().find(|b| b.0 != a.0).map(|_| a))
        else {
            continue;
        };
        let bind = |name: &str, value: Expr| {
            ExprKind::Bind(Arc::new(BindExpr {
                rec: false,
                pattern: StructurePattern::Bind(Name::from(name)),
                typ: None,
                value,
            }))
            .to_expr_nopos()
        };
        let held = ExprKind::Ref { name: ModPath::from(["tm__0"]) }.to_expr_nopos();
        let writer =
            ExprKind::ByRef(Mutability::Mut, Arc::new(held.clone())).to_expr_nopos();
        // the one instance is a cell every value of it flows into: a value
        // taking only the first use's type, written there, is what the
        // other use's argument cannot pass
        let mut narrow = l.as_ref().clone();
        let mut args: Vec<Arg> = narrow.args.iter().cloned().collect();
        let Some(first) = args.iter_mut().find(|a| matches!(a.kind, ArgKind::Positional))
        else {
            continue;
        };
        first.constraint = Some(Type::Primitive((*ta).into()));
        narrow.args = Arc::from(args);
        narrow.constraints = held_constraints(&narrow);
        let narrowed = ExprKind::Lambda(Arc::new(narrow)).to_expr_nopos();
        let write = ExprKind::Connect {
            name: ModPath::from(["tm__1"]),
            at: Default::default(),
            value: Arc::new(narrowed),
            deref: true,
        }
        .to_expr_nopos();
        let wrapped = ExprKind::Block {
            exprs: Arc::from_iter([
                bind("tm__0", b.value.clone()),
                bind("tm__1", writer),
                write,
                held,
            ]),
        }
        .to_expr_nopos();
        let cand = mutate::replace(root, at + 1, &wrapped);
        // every value use or holder built from `f` shares the wrapped binding's
        // cells, so the checker refuses at whichever reached use conflicts first
        let sites = affected_stmts(block, si, &f.name);
        let probe = finish(Family::MonoReuse, at, &cand, |back, _| {
            sites.iter().map(|j| nth_stmt(back, *j).and_then(span)).collect()
        });
        out.extend(probe);
        taken += 1;
    }
}

/// The calls of `f` and the references to `f` (preorder indices from
/// `idx`) that `f`'s binding reaches under `e`; a call's own callee is
/// among the references.
fn uses_reached(
    e: &Expr,
    f: &str,
    reached: bool,
    idx: &mut usize,
    calls: &mut Vec<usize>,
    refs: &mut Vec<usize>,
) {
    let is_f =
        |n: &Expr| matches!(&n.kind, ExprKind::Ref { name } if name.to_string() == f);
    typemorph::for_each_reached(e, f, reached, idx, &mut |at, n| match &n.kind {
        ExprKind::Apply(ap) if is_f(&ap.function) => calls.push(at),
        _ if is_f(n) => refs.push(at),
        _ => (),
    });
}

/// Family 5. A select over a set of variants with no catch-all and no
/// type-test arm gets a scrutinee widened by a tag it never names: the
/// new member is not covered.
fn variant_widen(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let block = match &root.kind {
        ExprKind::Block { exprs } => &exprs[..],
        _ => &[],
    };
    let sizes = mutate::sizes(root);
    let stmts = mutate::top_statements(root, &sizes);
    let mut taken = 0usize;
    for i in spread(pre.len()) {
        if taken >= cap {
            break;
        }
        let e = &pre[i];
        let ExprKind::Select(SelectExpr { arg, arms }) = &e.kind else { continue };
        let covers_all = arms.iter().any(|(p, _)| {
            p.type_predicate.is_some() || catches_any(&p.structure_predicate)
        });
        if covers_all {
            continue;
        }
        let Some(t) = types.of(arg).first() else { continue };
        // a scrutinee its arms type (a ⊥ let, a raise) takes the fresh tag
        // as its type rather than refusing it
        let si = stmts.iter().rposition(|(_, at, _)| *at <= i).unwrap_or(0);
        if !only_variants(t)
            || typemorph::leaks_binds(arg)
            || open_init(types, block, si, arg)
        {
            continue;
        }
        let fresh =
            ExprKind::Variant { tag: ArcStr::from("Tm__1"), args: Arc::from_iter([]) };
        let widened = widen(arg, fresh.to_expr_nopos());
        let cand = mutate::replace(root, i + 1, &widened);
        // the select keeps its preorder index: its scrutinee comes after it
        let probe = finish(Family::VariantWiden, i, &cand, |_, pre| {
            vec![pre.get(i).and_then(span)]
        });
        out.extend(probe);
        taken += 1;
    }
}

/// Whether every member of `t` is a variant (a bare one, or a set of
/// them).
fn only_variants(t: &Type) -> bool {
    let variant = |m: &Type| m.with_deref(|d| matches!(d, Some(Type::Variant(..))));
    t.with_deref(|d| match d {
        Some(Type::Variant(..)) => true,
        Some(Type::Set(ts)) => !ts.is_empty() && ts.iter().all(variant),
        _ => false,
    })
}

fn bool_arm(b: bool) -> Pattern {
    plain_arm(StructurePattern::literal(netidx_value::Value::Bool(b)))
}

/// An arm's pattern of `structure_predicate` alone.
fn plain_arm(structure_predicate: StructurePattern) -> Pattern {
    Pattern {
        type_predicate: None,
        structure_predicate,
        guard: None,
        pos: WrittenAt::NOWHERE,
        end: WrittenAt::NOWHERE,
    }
}

/// Parse one or more semicolon-separated statements into canonical AST nodes.
fn parse_stmts(src: &str) -> Option<Vec<Expr>> {
    let wrapped = format_compact!("{{ {src}; 0 }}");
    let e = parser::parse_one(&wrapped).ok()?;
    match &e.kind {
        ExprKind::Block { exprs } if exprs.len() >= 2 => {
            Some(exprs[..exprs.len() - 1].to_vec())
        }
        _ => None,
    }
}

/// Parse one or more `sig` items into canonical `SigItem`s via a dummy dynamic module.
fn parse_sig_items(src: &str) -> Option<Vec<SigItem>> {
    let wrapped =
        format_compact!("mod tm__m dynamic {{ sig {{ {src} }}; source \"0\" }}");
    let e = parser::parse_one(&wrapped).ok()?;
    match &e.kind {
        ExprKind::Module { value, .. } => match &**value {
            ModuleKind::Dynamic { sig, .. } => Some(sig.items.to_vec()),
            _ => None,
        },
        _ => None,
    }
}

/// A primitive type `t` neither contains nor is contained by (matching
/// [`disjoint_literal`]).
fn disjoint_prim(t: &Type) -> Option<Typ> {
    let prim = t.with_deref(|d| match d {
        Some(Type::Primitive(p)) => Some(Some(*p)),
        Some(Type::Struct(_) | Type::Tuple(_) | Type::Array(_) | Type::Map { .. }) => {
            Some(None)
        }
        _ => None,
    })?;
    match prim {
        None => Some(Typ::String),
        Some(p) => {
            [Typ::String, Typ::Bool, Typ::I64].into_iter().find(|k| !p.contains(*k))
        }
    }
}

/// The first positional parameter `x: 'a` of `l` typed directly by a type
/// variable.
fn top_tvar_param(l: &LambdaExpr) -> Option<(&Name, &TVar)> {
    l.args.iter().filter(|a| !a.kind.is_labeled()).find_map(|a| {
        let StructurePattern::Bind(x) = &a.pattern else { return None };
        let Some(Type::TVar(tv)) = a.constraint.as_ref() else { return None };
        Some((x, tv))
    })
}

/// Whether `name` appears inside any typedef application (`Type::Ref`) in `t`.
fn tvar_in_ref(t: &Type, name: &str) -> bool {
    match t {
        Type::Ref(tr) => tr.params.iter().any(|p| names(p, name)),
        _ => {
            let mut found = false;
            t.for_each_child(&mut |c| found |= tvar_in_ref(c, name));
            found
        }
    }
}

/// Build a candidate block with `stmts_in` inserted at `at` and emit a probe
/// whose right sites are `expect_stmts`.
fn insert_block_probe(
    block: &[Expr],
    at: usize,
    stmts_in: Vec<Expr>,
    family: Family,
    site: usize,
    expect_stmts: &[usize],
    out: &mut Vec<RejectProbe>,
) {
    let mut v: LPooled<Vec<Expr>> = LPooled::take();
    v.reserve(block.len() + stmts_in.len());
    v.extend_from_slice(&block[..at]);
    v.extend(stmts_in);
    v.extend_from_slice(&block[at..]);
    let cand = ExprKind::Block { exprs: Arc::from_iter(v.drain(..)) }.to_expr_nopos();
    out.extend(finish(family, site, &cand, |back, _| {
        expect_stmts.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
    }));
}

/// Family 13. A top-level generic lambda `let f = |.., x: 'a, ..| body`
/// gets an outer open cell `let tm__0 = never()` before it and a write inside
/// `f`'s body escaping rigid `'a` in an invariant (`&mut x`) or contravariant
/// typedef (`type Tm__0<'p> = fn('p) -> i64`) position: `Solving::extrude`
/// preserves invariance/contravariance and refuses the escaping declared
/// variable. Right site: `let tm__0` and the mutated `let f`.
fn escape_mut(root: &Expr, cap: usize, out: &mut Vec<RejectProbe>) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let mut taken = 0usize;
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::Bind(b) = &block[si].kind else { continue };
        let (StructurePattern::Bind(fname), None, false) = (&b.pattern, &b.typ, b.rec)
        else {
            continue;
        };
        if writes(block, &fname.name) {
            continue;
        }
        let ExprKind::Lambda(l) = &b.value.kind else { continue };
        let LambdaBody::Expr(body) = &l.body else { continue };
        let Some((x, tv)) = top_tvar_param(l) else { continue };
        let (prefix_src, body_prefix_src) = match taken % 2 {
            0 => ("let tm__0 = never()".to_string(), format!("tm__0 <- &mut {}", x.name)),
            _ => (
                "type Tm__0<'p> = fn('p) -> i64; let tm__0 = never()".to_string(),
                format!("let tm__1: Tm__0<'{}> = |tm__2| 0; tm__0 <- tm__1", tv.name),
            ),
        };
        let Some(prefix) = parse_stmts(&prefix_src) else { continue };
        let Some(mut inner) = parse_stmts(&body_prefix_src) else { continue };
        inner.push(body.clone());
        let new_body = ExprKind::Block { exprs: Arc::from_iter(inner) }.to_expr_nopos();
        let lambda = ExprKind::Lambda(Arc::new(LambdaExpr {
            body: LambdaBody::Expr(new_body),
            ..(**l).clone()
        }))
        .to_expr_nopos();
        let new_bind =
            ExprKind::Bind(Arc::new(BindExpr { value: lambda, ..(**b).clone() }))
                .to_expr(block[si].pos);
        let shift = prefix.len();
        let mut v: LPooled<Vec<Expr>> = LPooled::take();
        v.extend_from_slice(&block[..si]);
        v.extend(prefix);
        v.push(new_bind);
        v.extend_from_slice(&block[si + 1..]);
        let cand = ExprKind::Block { exprs: Arc::from_iter(v.drain(..)) }.to_expr_nopos();
        let sites: Vec<usize> = (si..=si + shift).collect();
        out.extend(finish(Family::EscapeMut, si, &cand, |back, _| {
            sites.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
        }));
        taken += 1;
    }
}

/// Family 14. Contravariant and invariant parametric typedef subtyping:
/// (a) an existing 1-parameter alias `type Foo<'a> = ...` whose body uses `'a`
/// in an optional-label param (`DefaultType::Param`, invariant), explicit
/// default (`DefaultType::Of`, covariant), contravariant fn param, or `&mut 'a`
/// (invariant) gets an ill-typed coercion right after it; (b) a top-level
/// concrete non-opaque `let` of type `T` with disjoint primitive `U` gets a
/// synthetic typedef and coercion exercising `DefaultType::Param` invariance,
/// `DefaultType::Of` covariance, and `fn('a) -> i64` contravariance over `T`
/// and `U`. Right site: the coercion lambda.
fn variance_coerce(root: &Expr, types: &TypeMap, cap: usize, out: &mut Vec<RejectProbe>) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let mut taken = 0usize;
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::TypeDef(td) = &block[si].kind else { continue };
        if td.params.len() != 1 || td.params[0].1.is_some() {
            continue;
        }
        let TypeDefBody::Alias(body) = &td.body else { continue };
        let pname = &*td.params[0].0.name;
        let coerce = match body {
            Type::Fn(ft) if ft.quantifiers.is_empty() => {
                let in_opt_param = ft.args.iter().any(|a| {
                    matches!(
                        &a.kind,
                        FnArgKind::Labeled { default: Some(DefaultType::Param), .. }
                    ) && names(&a.typ, pname)
                });
                let in_default_of = ft.args.iter().any(|a| {
                    matches!(
                        &a.kind,
                        FnArgKind::Labeled { default: Some(DefaultType::Of(d)), .. }
                            if names(d, pname)
                    )
                });
                let in_pos_or_req =
                    ft.args.iter().any(|a| !a.has_default() && names(&a.typ, pname));
                let in_out = names(&ft.rtype, pname) || names(&ft.throws, pname);
                let in_any_arg_typ = ft.args.iter().any(|a| names(&a.typ, pname));
                if in_opt_param && !in_default_of {
                    Some(format!(
                        "let tm__0 = |tm__1: {}<[i64, string]>| -> {}<i64> tm__1",
                        td.name, td.name
                    ))
                } else if in_default_of && !in_any_arg_typ && !in_out {
                    Some(format!(
                        "let tm__0 = |tm__1: {}<string>| -> {}<i64> tm__1",
                        td.name, td.name
                    ))
                } else if in_pos_or_req && !in_out && !in_default_of && !in_opt_param {
                    Some(format!(
                        "let tm__0 = |tm__1: {}<i64>| -> {}<[i64, string]> tm__1",
                        td.name, td.name
                    ))
                } else {
                    None
                }
            }
            Type::ByRef(Mutability::Mut, inner) if names(inner, pname) => Some(format!(
                "let tm__0 = |tm__1: {}<[i64, string]>| -> {}<i64> tm__1",
                td.name, td.name
            )),
            _ => None,
        };
        let Some(src) = coerce else { continue };
        let Some(stmts_in) = parse_stmts(&src) else { continue };
        if si + 1 < block.len() {
            insert_block_probe(
                block,
                si + 1,
                stmts_in,
                Family::VarianceCoerce,
                si,
                &[si + 1],
                out,
            );
            taken += 1;
        }
    }
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::Bind(b) = &block[si].kind else { continue };
        let Some(t) = types.of(&b.value).first() else { continue };
        let forbidden = holds(t, &|d| {
            matches!(d, Type::Bottom | Type::Fn(_) | Type::Error(_) | Type::ByRef(..))
        });
        if !concrete(t) || opaque(t) || forbidden {
            continue;
        }
        let Some(u) = disjoint_prim(t) else { continue };
        let t_str = t.resolve_tvars().to_string();
        let u_str = Type::Primitive(u.into()).to_string();
        let src = match taken % 3 {
            0 => format!(
                "type Tm__0<'a> = fn(?#x: 'a) -> i64; \
                 let tm__0 = |tm__1: Tm__0<[{t_str}, {u_str}]>| -> Tm__0<{t_str}> tm__1"
            ),
            1 => format!(
                "type Tm__0<'a> = fn(?#x: [{t_str}, {u_str}] = 'a) -> i64; \
                 let tm__0 = |tm__1: Tm__0<{u_str}>| -> Tm__0<{t_str}> tm__1"
            ),
            _ => format!(
                "type Tm__0<'a> = fn('a) -> i64; \
                 let tm__0 = |tm__1: Tm__0<{t_str}>| -> Tm__0<[{t_str}, {u_str}]> tm__1"
            ),
        };
        let Some(stmts_in) = parse_stmts(&src) else { continue };
        insert_block_probe(
            block,
            si,
            stmts_in,
            Family::VarianceCoerce,
            si,
            &[si, si + 1],
            out,
        );
        taken += 1;
    }
}

/// Family 15. A top-level generic lambda `let f = |.., x: 'a, ..| body`
/// whose declared variable `'a` is unguarded (no bound other than `Any`, and not
/// given a bound via a typedef application in `l`'s signature) gets a `?` strip
/// over an error union holding `'a` inside a local `catch(tm__e) 0` block —
/// cycling across (0) deferred open cell (`let tm__1 = never(); tm__1 <-
/// error(`Tm__0); tm__1 <- x; tm__1?`), (1) direct union (`let tm__1: ['a,
/// Error<`Tm__0>] = x; tm__1?`), and (2) deferred alias (`type Tm__0<'p> = 'p`).
/// `bounds::strip` refuses every mode unless `'a: NoError` is declared.
fn qop_no_error(root: &Expr, pre: &[Expr], cap: usize, out: &mut Vec<RejectProbe>) {
    const ERROR_ADMITTING_TRAITS: [&str; 3] = ["Eq", "Ord", "Display"];
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let allows_error = |bound: &Type| match bound {
        Type::Any | Type::Bound(Bound::Discernible | Bound::Ordered) => true,
        Type::Ref(tr) => {
            tr.params.is_empty()
                && Path::basename(&tr.name.0)
                    .is_some_and(|n| ERROR_ADMITTING_TRAITS.contains(&n))
        }
        _ => false,
    };
    let mut taken = 0usize;
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::Bind(b) = &block[si].kind else { continue };
        let (StructurePattern::Bind(fname), None, false) = (&b.pattern, &b.typ, b.rec)
        else {
            continue;
        };
        if writes(block, &fname.name) {
            continue;
        }
        let ExprKind::Lambda(l) = &b.value.kind else { continue };
        let LambdaBody::Expr(body) = &l.body else { continue };
        let Some((x, tv)) = top_tvar_param(l) else { continue };
        let unguarded = l
            .constraints
            .iter()
            .filter(|(c, _)| c.name == tv.name)
            .all(|(_, bound)| allows_error(bound));
        let in_typedef = l
            .args
            .iter()
            .filter_map(|a| a.constraint.as_ref())
            .chain(&l.rtype)
            .chain(&l.throws)
            .any(|t| tvar_in_ref(t, &tv.name));
        if !unguarded || in_typedef {
            continue;
        }
        let (outer_prefix, probe_src) = match taken % 3 {
            0 => (
                None,
                format!(
                    "let tm__0 = {{ catch(tm__e) 0; let tm__1 = never(); \
                     tm__1 <- error(`Tm__0); tm__1 <- {}; tm__1? }}",
                    x.name
                ),
            ),
            1 => (
                None,
                format!(
                    "let tm__0 = {{ catch(tm__e) 0; let tm__1: ['{}, Error<`Tm__0>] = {}; \
                     tm__1? }}",
                    tv.name, x.name
                ),
            ),
            _ => (
                Some("type Tm__0<'p> = 'p"),
                format!(
                    "let tm__0 = {{ catch(tm__e) 0; let tm__1: Tm__0<'{}> = {}; \
                     let tm__2 = never(); tm__2 <- error(`Tm__0); tm__2 <- tm__1; \
                     tm__2? }}",
                    tv.name, x.name
                ),
            ),
        };
        let Some(mut inner) = parse_stmts(&probe_src) else { continue };
        inner.push(body.clone());
        let new_body = ExprKind::Block { exprs: Arc::from_iter(inner) }.to_expr_nopos();
        let lambda = ExprKind::Lambda(Arc::new(LambdaExpr {
            body: LambdaBody::Expr(new_body),
            ..(**l).clone()
        }))
        .to_expr_nopos();
        let new_bind =
            ExprKind::Bind(Arc::new(BindExpr { value: lambda, ..(**b).clone() }))
                .to_expr(block[si].pos);
        let prefix = match outer_prefix {
            Some(s) => match parse_stmts(s) {
                Some(p) => p,
                None => continue,
            },
            None => Vec::new(),
        };
        let shift = prefix.len();
        let mut v: LPooled<Vec<Expr>> = LPooled::take();
        v.extend_from_slice(&block[..si]);
        v.extend(prefix);
        v.push(new_bind);
        v.extend_from_slice(&block[si + 1..]);
        let cand = ExprKind::Block { exprs: Arc::from_iter(v.drain(..)) }.to_expr_nopos();
        out.extend(finish(Family::QopNoError, si, &cand, |back, _| {
            vec![nth_stmt(back, si + shift).and_then(span)]
        }));
        taken += 1;
    }
    // Also exercise `?` over unguarded rigid unions on subjects that use `?`/`catch`
    if taken < cap
        && pre.iter().any(|e| matches!(e.kind, ExprKind::Qop { .. } | ExprKind::Catch(_)))
    {
        for si in spread(block.len()) {
            if taken >= cap {
                break;
            }
            let (src, expect_offset) = match taken % 3 {
                0 => (
                    "let tm__0 = |tm__x: 'a| { catch(tm__e) 0; let tm__1 = never(); \
                     tm__1 <- error(`Tm__0); tm__1 <- tm__x; tm__1? }",
                    0,
                ),
                1 => (
                    "let tm__0 = |tm__x: ['a, Error<`Tm__0>]| { catch(tm__e) 0; tm__x? }",
                    0,
                ),
                _ => (
                    "type Tm__0<'p> = 'p; \
                     let tm__0 = |tm__x: Tm__0<'a>| { catch(tm__e) 0; let tm__1 = never(); \
                     tm__1 <- error(`Tm__0); tm__1 <- tm__x; tm__1? }",
                    1,
                ),
            };
            let Some(stmts_in) = parse_stmts(src) else { continue };
            insert_block_probe(
                block,
                si,
                stmts_in,
                Family::QopNoError,
                si,
                &[si + expect_offset],
                out,
            );
            taken += 1;
        }
    }
}

/// Family 16. Adding unexpected type arguments (`<i64>` or `<'_>`) to
/// a trait bound (`TypeRef::check_trait_bound_params` via `Type::check_bound`
/// and `TypeRef::check_application`): (a) mutates any existing trait bound in a
/// lambda, typedef parameter, or impl header; (b) inserts a bounded lambda after
/// any local `trait T` declaration; (c) adds `core::Eq<i64>` or
/// `core::Collection<i64>` to a top-level generic lambda's constraints.
fn trait_bound_args(root: &Expr, pre: &[Expr], cap: usize, out: &mut Vec<RejectProbe>) {
    const BUILTIN_TRAITS: [&str; 12] = [
        "Eq",
        "Ord",
        "Display",
        "Cast",
        "Collection",
        "CoreCollection",
        "Read",
        "Write",
        "Lines",
        "Close",
        "Seek",
        "Socket",
    ];
    let mut local_traits: LPooled<AHashSet<&str>> = LPooled::take();
    let mut local_types: LPooled<AHashSet<&str>> = LPooled::take();
    for e in pre {
        match &e.kind {
            ExprKind::Trait(t) => {
                local_traits.insert(t.name.as_str());
            }
            ExprKind::TypeDef(td) => {
                local_types.insert(td.name.as_str());
            }
            _ => (),
        }
    }
    let is_trait_ref = |tr: &TypeRef| {
        tr.params.is_empty()
            && Path::basename(&tr.name.0).is_some_and(|n| {
                local_traits.contains(n)
                    || (BUILTIN_TRAITS.contains(&n) && !local_types.contains(n))
            })
    };
    let add_arg = |tr: &TypeRef, hole: bool| {
        let arg = if hole { Type::Hole } else { Type::Primitive(Typ::I64.into()) };
        Type::Ref(Gc::new(TypeRef::synthetic(
            tr.scope.clone(),
            tr.name.clone(),
            GcSlice::from_iter([arg]),
        )))
    };
    let mut taken = 0usize;
    // (a) mutate existing trait bounds in lambdas, typedefs, and impl headers
    for i in spread(pre.len()) {
        if taken >= cap {
            break;
        }
        let repl =
            match &pre[i].kind {
                ExprKind::Lambda(l) => {
                    let pos = l.constraints.iter().position(
                        |(_, tc)| matches!(tc, Type::Ref(tr) if is_trait_ref(tr)),
                    );
                    pos.map(|k| {
                        let mut cs = l.constraints.to_vec();
                        if let Type::Ref(tr) = &cs[k].1 {
                            cs[k].1 = add_arg(tr, taken % 2 == 1);
                        }
                        ExprKind::Lambda(Arc::new(LambdaExpr {
                            constraints: Arc::from_iter(cs),
                            ..(**l).clone()
                        }))
                        .to_expr(pre[i].pos)
                    })
                }
                ExprKind::TypeDef(td) => {
                    let pos = td.params.iter().position(
                        |(_, tc)| matches!(tc, Some(Type::Ref(tr)) if is_trait_ref(tr)),
                    );
                    pos.map(|k| {
                        let mut ps = td.params.to_vec();
                        if let Some(Type::Ref(tr)) = &ps[k].1 {
                            ps[k].1 = Some(add_arg(tr, false));
                        }
                        ExprKind::TypeDef(Arc::new(TypeDefExpr {
                            params: Arc::from_iter(ps),
                            ..(**td).clone()
                        }))
                        .to_expr(pre[i].pos)
                    })
                }
                ExprKind::Impl(im) => {
                    let pos = im.head.constraints.iter().position(
                        |(_, tc)| matches!(tc, Type::Ref(tr) if is_trait_ref(tr)),
                    );
                    pos.map(|k| {
                        let mut cs = im.head.constraints.to_vec();
                        if let Type::Ref(tr) = &cs[k].1 {
                            cs[k].1 = add_arg(tr, false);
                        }
                        ExprKind::Impl(Arc::new(ImplExpr {
                            head: ImplHead {
                                constraints: Arc::from_iter(cs),
                                ..im.head.clone()
                            },
                            ..(**im).clone()
                        }))
                        .to_expr(pre[i].pos)
                    })
                }
                _ => None,
            };
        let Some(repl) = repl else { continue };
        let cand = mutate::replace(root, i, &repl);
        out.extend(finish(Family::TraitBoundArgs, i, &cand, |_, pre| {
            vec![pre.get(i).and_then(span)]
        }));
        taken += 1;
    }
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    // (b) bounded lambda after any local `trait T`
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::Trait(t) = &block[si].kind else { continue };
        if si + 1 >= block.len() {
            continue;
        }
        let src = format!("let tm__0 = 'tm__a: {}<i64> |tm__x: 'tm__a| -> i64 0", t.name);
        let Some(stmts_in) = parse_stmts(&src) else { continue };
        insert_block_probe(
            block,
            si + 1,
            stmts_in,
            Family::TraitBoundArgs,
            si,
            &[si + 1],
            out,
        );
        taken += 1;
    }
    // (c) add `core::Eq<i64>` or `core::Collection<i64>` to a top-level generic lambda
    let sizes = mutate::sizes(root);
    let stmts = mutate::top_statements(root, &sizes);
    for k in spread(stmts.len()) {
        if taken >= cap {
            break;
        }
        let (si, at, stmt) = stmts[k];
        let ExprKind::Bind(b) = &stmt.kind else { continue };
        let (StructurePattern::Bind(_), None, false) = (&b.pattern, &b.typ, b.rec) else {
            continue;
        };
        let ExprKind::Lambda(l) = &b.value.kind else { continue };
        let Some((_, tv)) = top_tvar_param(l) else { continue };
        let bad = match taken % 2 {
            0 => parser::parse_type("core::Eq<i64>").ok(),
            _ => parser::parse_type("core::Collection<i64>").ok(),
        };
        let Some(bad) = bad else { continue };
        let mut cs = l.constraints.to_vec();
        cs.push((tv.clone(), bad));
        let lambda = ExprKind::Lambda(Arc::new(LambdaExpr {
            constraints: Arc::from_iter(cs),
            ..(**l).clone()
        }))
        .to_expr_nopos();
        let cand = mutate::replace(root, at + 1, &lambda);
        out.extend(finish(Family::TraitBoundArgs, at, &cand, |back, _| {
            vec![nth_stmt(back, si).and_then(span)]
        }));
        taken += 1;
    }
}

/// Whether `t` is a constructor trait (a method signature applies `self<..>`).
fn is_hole_trait(t: &TraitExpr) -> bool {
    fn has_self_app(ty: &Type) -> bool {
        match ty {
            Type::App(c, _) => matches!(&**c, Type::TVar(tv) if &*tv.name == "self"),
            _ => {
                let mut found = false;
                ty.for_each_child(&mut |c| found |= has_self_app(c));
                found
            }
        }
    }
    t.methods.iter().any(|m| {
        m.typ.args.iter().any(|a| has_self_app(&a.typ))
            || has_self_app(&m.typ.rtype)
            || has_self_app(&m.typ.throws)
    })
}

/// Family 17. Implementing a trait through a 2-hop alias to
/// a forbidden or foreign target (`traits::resolve_target` + `check_target`):
/// (a) mutates an existing local-trait `impl` target to a 2-hop alias to a
/// union, `Any`, or the trait itself; (b) appends a 2-hop union `impl` after a
/// local `trait`; (c) inserts a foreign orphan 2-hop alias impl (`core::Collection`
/// for `Array<'_>` or `sys::io::Close` for `sys::process::Proc`) beside a
/// top-level `type` or `mod`.
fn alias_orphan(root: &Expr, cap: usize, out: &mut Vec<RejectProbe>) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let mut local_traits: LPooled<AHashSet<&str>> = LPooled::take();
    for s in block.iter() {
        if let ExprKind::Trait(t) = &s.kind
            && !t.sealed
        {
            local_traits.insert(t.name.as_str());
        }
    }
    let mut taken = 0usize;
    // (a) mutate existing local-trait impl target to 2-hop forbidden alias
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::Impl(im) = &block[si].kind else { continue };
        if !im.head.params.is_empty() || !im.head.constraints.is_empty() {
            continue;
        }
        let tname = im.head.trait_name.to_string();
        if !local_traits.contains(tname.as_str()) {
            continue;
        }
        let holes = im.head.target.holes();
        let (alias_src, target_src) = match holes {
            0 => match taken % 3 {
                0 => (
                    "type Tm__0 = [i64, string]; type Tm__1 = Tm__0".to_string(),
                    "Tm__1",
                ),
                1 => ("type Tm__0 = Any; type Tm__1 = Tm__0".to_string(), "Tm__1"),
                _ => (format!("type Tm__0 = {tname}; type Tm__1 = Tm__0"), "Tm__1"),
            },
            1 => (
                "type Tm__0<'a> = [i64, 'a]; type Tm__1<'a> = Tm__0<'a>".to_string(),
                "Tm__1<'_>",
            ),
            _ => continue,
        };
        let Some(aliases) = parse_stmts(&alias_src) else { continue };
        let Ok(target) = parser::parse_type(target_src) else { continue };
        let shift = aliases.len();
        let new_impl = ExprKind::Impl(Arc::new(ImplExpr {
            head: ImplHead { target, ..im.head.clone() },
            ..(**im).clone()
        }))
        .to_expr(block[si].pos);
        let mut v: LPooled<Vec<Expr>> = LPooled::take();
        v.extend_from_slice(&block[..si]);
        v.extend(aliases);
        v.push(new_impl);
        v.extend_from_slice(&block[si + 1..]);
        let cand = ExprKind::Block { exprs: Arc::from_iter(v.drain(..)) }.to_expr_nopos();
        let sites: Vec<usize> = (si..=si + shift).collect();
        out.extend(finish(Family::AliasOrphan, si, &cand, |back, _| {
            sites.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
        }));
        taken += 1;
    }
    // (b) 2-hop forbidden-target impl right after any local `trait T`
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::Trait(t) = &block[si].kind else { continue };
        if t.sealed || !t.supers.is_empty() || si + 1 >= block.len() {
            continue;
        }
        let src = match is_hole_trait(t) {
            true => format!(
                "type Tm__0<'a> = [i64, 'a]; type Tm__1<'a> = Tm__0<'a>; \
                 impl {} for Tm__1<'_> {{}}",
                t.name
            ),
            false => format!(
                "type Tm__0 = [i64, string]; type Tm__1 = Tm__0; \
                 impl {} for Tm__1 {{}}",
                t.name
            ),
        };
        let Some(stmts_in) = parse_stmts(&src) else { continue };
        insert_block_probe(
            block,
            si + 1,
            stmts_in,
            Family::AliasOrphan,
            si,
            &[si + 3],
            out,
        );
        taken += 1;
    }
    // (c) foreign orphan 2-hop alias impl beside a top-level `type` or `mod`
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let is_site =
            matches!(block[si].kind, ExprKind::TypeDef(_) | ExprKind::Module { .. })
                || matches!(&block[si].kind, ExprKind::Bind(b)
                if matches!(b.value.kind, ExprKind::Module { .. }));
        if !is_site {
            continue;
        }
        let src = match taken % 2 {
            0 => {
                "type Tm__0<'a> = Array<'a>; type Tm__1<'a> = Tm__0<'a>; \
                  impl core::Collection for Tm__1<'_> {}"
            }
            _ => {
                "type Tm__0 = sys::process::Proc; type Tm__1 = Tm__0; \
                  impl sys::io::Close for Tm__1 {}"
            }
        };
        let Some(stmts_in) = parse_stmts(src) else { continue };
        insert_block_probe(block, si, stmts_in, Family::AliasOrphan, si, &[si + 2], out);
        taken += 1;
    }
}

/// Rewrite one recursive `Type::Ref` to `tname` inside `ty` so a parameter
/// passed as its own formal `'a` is wrapped in `Array<'a>` (expansive recursion).
fn make_expansive(ty: &Type, tname: &str, params: &[ArcStr], done: &mut bool) -> Type {
    if *done {
        return ty.clone();
    }
    if let Type::Ref(tr) = ty
        && Path::basename(&tr.name.0) == Some(tname)
        && tr.params.len() == params.len()
        && let Some(k) =
            tr.params.iter().enumerate().position(
                |(j, arg)| matches!(arg, Type::TVar(tv) if tv.name == params[j]),
            )
    {
        *done = true;
        let mut new_params: LPooled<Vec<Type>> = tr.params.iter().cloned().collect();
        new_params[k] = Type::Array(Gc::new(new_params[k].clone()));
        return Type::Ref(Gc::new(TypeRef::synthetic(
            tr.scope.clone(),
            tr.name.clone(),
            GcSlice::from_iter(new_params.drain(..)),
        )));
    }
    ty.cow_children(&mut |c| {
        if *done {
            return None;
        }
        let next = make_expansive(c, tname, params, done);
        (*done).then_some(next)
    })
    .unwrap_or_else(|| ty.clone())
}

/// Family 18. Non-contractive and expansive forward typedef
/// cycles (`Type::reaches_unguarded`, `typ::expansive`, `bind_sig_item`):
/// (a) wraps a recursive parameter argument in `Array<'a>` on an existing
/// recursive parametric typedef; (b) appends forward non-contractive or
/// expansive typedef pairs into an existing dynamic module's `sig`; (c) inserts
/// forward 2-hop alias non-contractive or expansive typedefs beside any
/// top-level `type`.
fn non_contractive(root: &Expr, pre: &[Expr], cap: usize, out: &mut Vec<RejectProbe>) {
    let mut taken = 0usize;
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    // (a) make an existing recursive parametric typedef expansive
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::TypeDef(td) = &block[si].kind else { continue };
        if td.params.is_empty() || td.params.iter().any(|(_, c)| c.is_some()) {
            continue;
        }
        let TypeDefBody::Alias(body) = &td.body else { continue };
        let pnames: Vec<ArcStr> =
            td.params.iter().map(|(tv, _)| tv.name.clone()).collect();
        let mut done = false;
        let grown = make_expansive(body, td.name.as_str(), &pnames, &mut done);
        if !done {
            continue;
        }
        let mut v: LPooled<Vec<Expr>> = block.iter().cloned().collect();
        v[si] = ExprKind::TypeDef(Arc::new(TypeDefExpr {
            body: TypeDefBody::Alias(grown),
            ..(**td).clone()
        }))
        .to_expr(block[si].pos);
        let cand = ExprKind::Block { exprs: Arc::from_iter(v.drain(..)) }.to_expr_nopos();
        out.extend(finish(Family::NonContractive, si, &cand, |back, _| {
            vec![nth_stmt(back, si).and_then(span)]
        }));
        taken += 1;
    }
    // (b) inject forward non-contractive / expansive typedefs into an existing
    // dynamic module's `sig`
    for i in spread(pre.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::Module { name, value } = &pre[i].kind else { continue };
        let ModuleKind::Dynamic { sig, source } = &**value else { continue };
        let src = match taken % 2 {
            0 => "type Tm__0 = Tm__1<[i64, Tm__0]>; type Tm__1<'a> = 'a",
            _ => {
                "type Tm__0<'a> = [`Tm__N, `Tm__C(Tm__1<Array<'a>>)]; type Tm__1<'b> = Tm__0<'b>"
            }
        };
        let Some(extra) = parse_sig_items(src) else { continue };
        let mut items = sig.items.to_vec();
        items.extend(extra);
        let repl = ExprKind::Module {
            name: name.clone(),
            value: Arc::new(ModuleKind::Dynamic {
                sig: Sig { items: Arc::from_iter(items), ..sig.clone() },
                source: source.clone(),
            }),
        }
        .to_expr(pre[i].pos);
        let cand = mutate::replace(root, i, &repl);
        out.extend(finish(Family::NonContractive, i, &cand, |_, pre| {
            vec![pre.get(i).and_then(span)]
        }));
        taken += 1;
    }
    // (c) forward 2-hop alias non-contractive / expansive cycle beside any `type`
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        if !matches!(block[si].kind, ExprKind::TypeDef(_)) {
            continue;
        }
        let src = match taken % 2 {
            0 => "type Tm__0 = Tm__1<[i64, Tm__0]>; type Tm__1<'a> = 'a",
            _ => {
                "type Tm__0<'a> = [`Tm__N, `Tm__C(Tm__1<Array<'a>>)]; type Tm__1<'b> = Tm__0<'b>"
            }
        };
        let Some(stmts_in) = parse_stmts(src) else { continue };
        insert_block_probe(
            block,
            si,
            stmts_in,
            Family::NonContractive,
            si,
            &[si, si + 1],
            out,
        );
        taken += 1;
    }
}

/// Family 19. Abstract `Cast` soundness:
/// (a) an existing top-level 1-param `type Foo<'a> = Abstract<rep>` whose `rep`
/// mentions `'a` gets `impl Cast for Foo<fn(i64) -> i64> {}` (rep holds a
/// function after instantiation); (b) in a subject using `cast<..>` or
/// `Abstract<..>`, a concrete primitive `let v = e` (unwritten, unannotated) of
/// type `T` with disjoint primitive `U` gets a parameterized `type Tm__0<'a> =
/// Abstract<'a>` implementing `Cast` ONLY for `Tm__0<U>`, then casts `Tm__0<T>`
/// to `Tm__0<U>` or `[Tm__0<U>, null]` (`target_admits_abstract` +
/// `uncastable_source`), or attempts `impl Cast for Tm__0<fn(T) -> U> {}`.
fn abstract_cast(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let mut taken = 0usize;
    // (a) existing parameterized abstract type + fn rep in Cast impl
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::TypeDef(td) = &block[si].kind else { continue };
        if td.params.len() != 1 || td.params[0].1.is_some() || si + 1 >= block.len() {
            continue;
        }
        let TypeDefBody::Abstract(Some(rep)) = &td.body else { continue };
        if !names(rep, &td.params[0].0.name) {
            continue;
        }
        let src = format!("impl Cast for {}<fn(i64) -> i64> {{}}", td.name);
        let Some(stmts_in) = parse_stmts(&src) else { continue };
        insert_block_probe(
            block,
            si + 1,
            stmts_in,
            Family::AbstractCast,
            si,
            &[si + 1],
            out,
        );
        taken += 1;
    }
    // (b) cross-instantiation cast on subjects exercising `cast<..>` or `Abstract`
    let has_cast_or_abs = pre.iter().any(|e| match &e.kind {
        ExprKind::TypeCast { .. } => true,
        ExprKind::TypeDef(td) => matches!(td.body, TypeDefBody::Abstract(_)),
        _ => false,
    });
    if !has_cast_or_abs {
        return;
    }
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        if si + 1 >= block.len() {
            continue;
        }
        let ExprKind::Bind(b) = &block[si].kind else { continue };
        let (StructurePattern::Bind(v), None, false) = (&b.pattern, &b.typ, b.rec) else {
            continue;
        };
        if open_init(types, block, si, &b.value) || writes(&block[si + 1..], &v.name) {
            continue;
        }
        let Some(t) = types.of(&b.value).first() else { continue };
        let Some(prim) = primitive(t) else { continue };
        let Some(u) = disjoint_prim(t) else { continue };
        let t_str = Type::Primitive(prim.into()).to_string();
        let u_str = Type::Primitive(u.into()).to_string();
        let (src, expect_offset) = match taken % 3 {
            0 => (
                format!(
                    "type Tm__0<'a> = Abstract<'a>; \
                     impl Cast for Tm__0<{u_str}> {{}}; \
                     let tm__0: Tm__0<{t_str}> = Tm__0({}); \
                     let tm__1 = cast<Tm__0<{u_str}>>(tm__0)",
                    v.name
                ),
                3,
            ),
            1 => (
                format!(
                    "type Tm__0<'a> = Abstract<'a>; \
                     impl Cast for Tm__0<{u_str}> {{}}; \
                     let tm__0: Tm__0<{t_str}> = Tm__0({}); \
                     let tm__1 = cast<[Tm__0<{u_str}>, null]>(tm__0)",
                    v.name
                ),
                3,
            ),
            _ => (
                format!(
                    "type Tm__0<'a> = Abstract<'a>; \
                     impl Cast for Tm__0<fn({t_str}) -> {u_str}> {{}}"
                ),
                1,
            ),
        };
        let Some(stmts_in) = parse_stmts(&src) else { continue };
        insert_block_probe(
            block,
            si + 1,
            stmts_in,
            Family::AbstractCast,
            si,
            &[si + 1 + expect_offset],
            out,
        );
        taken += 1;
    }
}

/// Family 20. Whole-capture (`b@ Tm__0(_)`) over a parameterized `Abstract`
/// matched against `Any` has no single type holding every instance and must be
/// refused at the select pattern.
fn abstract_whole_capture(root: &Expr, cap: usize, out: &mut Vec<RejectProbe>) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let mut taken = 0usize;
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        if si + 1 >= block.len() {
            continue;
        }
        if !matches!(block[si].kind, ExprKind::Bind(_) | ExprKind::TypeDef(_)) {
            continue;
        }
        let src = match taken % 2 {
            0 => {
                "type Tm__B<'a> = Abstract<'a>; \
                 let tm__f = |x: Any| select x { b@ Tm__B(_) => b, _ => Tm__B(i64:0) }"
            }
            _ => {
                "type Tm__B<'a> = Abstract<'a>; \
                 let tm__x: Any = Tm__B(i64:1); \
                 let tm__r = select tm__x { b@ Tm__B(_) => b, _ => Tm__B(i64:0) }"
            }
        };
        let expect_offset = if taken % 2 == 0 { 1 } else { 2 };
        let Some(stmts_in) = parse_stmts(src) else { continue };
        insert_block_probe(
            block,
            si + 1,
            stmts_in,
            Family::AbstractWholeCapture,
            si,
            &[si + 1 + expect_offset],
            out,
        );
        taken += 1;
    }
}

/// Family 21. Partial struct pattern (`{a, ..}`) matching `Any` or an unbounded
/// rigid type variable `'t` must be refused at the select pattern.
fn partial_struct_any(root: &Expr, cap: usize, out: &mut Vec<RejectProbe>) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let mut taken = 0usize;
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        if si + 1 >= block.len() {
            continue;
        }
        if !matches!(block[si].kind, ExprKind::Bind(_)) {
            continue;
        }
        let src = match taken % 2 {
            0 => "let tm__ps = |x: Any| select x { {a, ..} => a, _ => i64:0 }",
            _ => "let tm__ps = |x: 't| -> i64 select x { {a, ..} => a, _ => i64:0 }",
        };
        let Some(stmts_in) = parse_stmts(src) else { continue };
        insert_block_probe(
            block,
            si + 1,
            stmts_in,
            Family::PartialStructAny,
            si,
            &[si + 1],
            out,
        );
        taken += 1;
    }
}
