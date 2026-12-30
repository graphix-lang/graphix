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
//! and expansive forward typedefs), 19 (abstract `Cast` violations),
//! 20 (a whole-capture pattern of a parameterized abstract type over
//! `Any`, `AbstractWholeCapture`), 21 (a partial struct pattern over
//! `Any` or an unbounded rigid variable, `PartialStructAny`), and 22
//! (a trait call over a union holding an unguarded variable without
//! `NoFun`, `TraitUnionNoFun`); see [`Family`] for the exhaustive list.

mod flow;
mod rules;

pub(crate) use flow::{open_init, writes};

use crate::{mutate, typemorph};
use ahash::AHashMap;
use arcstr::ArcStr;
use compact_str::format_compact;
use graphix_compiler::{
    SourcePosition, TypArc,
    env::Env,
    expr::{
        BinOp, Expr, ExprKind, LambdaExpr, ModuleKind, Origin, Pattern, SelectExpr,
        SigItem, Source, StructurePattern, WrittenAt, parser,
    },
    ide::ExprTypeSite,
    typ::{FnType, Type},
};
use netidx_core::path::Path;
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use std::fmt;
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
    TraitUnionNoFun,
}

impl Family {
    pub const ALL: [Family; 25] = [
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
        Family::TraitUnionNoFun,
    ];
}

impl Family {
    /// Whether `head`, a refusal's message, is one this family's rule
    /// gives: a refusal at the right site for another reason (a dead arm
    /// the mutation added) would hide the rule's regression.
    pub fn refuses_with(self, head: &str) -> bool {
        let says: &[&str] = match self {
            Family::MonoReuse => &[
                "does not contain",
                "and no value is both",
                "a generic function cannot capture",
            ],
            Family::RigidVar => &[
                "unbound",
                "which the signature does not declare",
                "but the declared variable",
            ],
            // a variable a select tests takes what the select's arms do
            Family::SharedVar => &[
                "does not contain",
                "missing match cases",
                "has no field",
                "expected struct not",
                "is not a struct",
                "the members' fields differ",
            ],
            Family::AbstractParam => &["does not contain"],
            // a call of a function value the check types says "no argument"
            Family::LabelUnknown => &["unknown labeled argument", "no argument #"],
            Family::LabelMissing => &["missing required argument"],
            Family::LabelDefault => {
                &["missing required argument", "does not contain fn(", "is required"]
            }
            Family::WidenConsumer | Family::WidenHop => &[
                "does not contain",
                "does not match",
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
                "a generic function cannot capture",
                "has no error and no null",
            ],
            Family::FunctionBound => &["must be Function here"],
            Family::RefWrite => &["read-only reference", "does not contain &"],
            Family::RefWiden => &["does not contain", "missing match cases"],
            Family::SameForm => &["the same runtime form"],
            Family::EscapeMut => &[
                "declared type variable meets a value from outside",
                "writes it to a binding outside its let",
            ],
            Family::VarianceCoerce => &["does not contain"],
            Family::QopNoError => &["NoError"],
            Family::TraitBoundArgs => &["takes no type arguments"],
            Family::AliasOrphan => &[
                "a union is never an implementation target",
                "not an implementation target",
                "a trait is not an implementation target",
                "must live in the type's package",
                "only the trait's own package",
                "a dynamic module may only implement",
            ],
            Family::NonContractive => &["refers back to itself", "grows its parameter"],
            Family::AbstractCast => &[
                "has no Cast implementation",
                "its representation holds a function or a reference",
            ],
            Family::AbstractWholeCapture => &["needs its instance"],
            Family::PartialStructAny => &["a partial struct pattern"],
            Family::TraitUnionNoFun => &["within NoFun", "may hold a function", "NoFun"],
        };
        says.iter().any(|s| head.contains(s))
    }
}

impl fmt::Display for Family {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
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
            Family::TraitUnionNoFun => "trait-union-nofun",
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
    /// Whether a reference here names a generalized binding (`Env::poly_binds`).
    poly_ref: bool,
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
            e.poly_ref |= s.bind.is_some_and(|id| env.poly_binds.contains(&id));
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
    fn declared(&self, f: &Expr) -> Option<TypArc<FnType>> {
        let t = self.entry(typemorph::unparen(f))?.declared.as_ref()?;
        t.with_deref(|d| match d {
            Some(Type::Fn(ft)) => Some(ft.clone()),
            _ => None,
        })
    }

    pub(crate) fn is_poly_ref(&self, e: &Expr) -> bool {
        self.entry(typemorph::unparen(e)).is_some_and(|x| x.poly_ref)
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
            let mut held: LPooled<AHashMap<usize, bool>> = LPooled::take();
            for p in ft.args.iter().map(|a| &a.typ).chain(&ft.vargs) {
                open_cells(p, true, &mut held)
            }
            let mut ret: LPooled<AHashMap<usize, bool>> = LPooled::take();
            open_cells(&ft.rtype, false, &mut ret);
            ret.iter().any(|(c, &lower_empty)| !held.contains_key(c) && lower_empty)
        }
        _ => false,
    })
}

/// The open cells `t` holds, by identity, bindings followed; with
/// `bounds`, those each one's bound holds too.
fn open_cells(t: &Type, bounds: bool, out: &mut AHashMap<usize, bool>) {
    match t {
        Type::TVar(tv) => match tv.open_cell() {
            Some(c) => {
                if out.insert(c.cell_addr(), c.cell_lower().is_empty()).is_none()
                    && bounds
                {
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
        Type::Scheme(sr) => {
            if out.insert(sr.slot_addr(), sr.lower().is_empty()).is_none() && bounds {
                for b in sr.bounds().iter() {
                    open_cells(b, bounds, out)
                }
            }
        }
        t => t.for_each_child(&mut |c| open_cells(c, bounds, out)),
    }
}

/// Whether `ori` is the VFS module named `module` (its origin is the
/// module's path).
pub fn in_module(ori: &Origin, module: &str) -> bool {
    matches!(&ori.source, Source::Vfs(m) if Path::basename(m) == Some(module))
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
        (Path::basename(path) == Some(module)).then_some(SourcePosition {
            line: line.parse().ok()?,
            column: column.parse().ok()?,
        })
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
    flow::mono_reuse(&root, &pre, types, cap, &mut out);
    flow::rigid_var(&root, cap, &mut out);
    flow::shared_var(&root, &pre, types, cap, &mut out);
    flow::labels(&root, &pre, types, cap, &mut out);
    flow::widen_consumer(&root, &pre, types, modules, cap, &mut out);
    flow::widen_through_let(&root, &pre, types, cap, &mut out);
    flow::variant_widen(&root, &pre, types, cap, &mut out);
    flow::retype(&root, &pre, types, cap, &mut out);
    flow::function_bound(&root, &pre, types, cap, &mut out);
    flow::references(&root, types, cap, &mut out);
    flow::same_form(&root, &pre, types, cap, &mut out);
    flow::abstract_param(&root, &pre, types, cap, &mut out);
    rules::escape_mut(&root, cap, &mut out);
    rules::variance_coerce(&root, types, cap, &mut out);
    rules::qop_no_error(&root, &pre, cap, &mut out);
    rules::trait_bound_args(&root, &pre, cap, &mut out);
    rules::alias_orphan(&root, cap, &mut out);
    rules::non_contractive(&root, &pre, cap, &mut out);
    rules::abstract_cast(&root, &pre, types, cap, &mut out);
    rules::abstract_whole_capture(&root, cap, &mut out);
    rules::partial_struct_any(&root, cap, &mut out);
    rules::trait_union_nofun(&root, cap, &mut out);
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

/// `e` widened by `u`: `select (i64:1 == i64:1) { true => e, false => u }`,
/// typed the union of the two whatever the scrutinee's value.
fn widen(e: &Expr, u: Expr) -> Expr {
    let one = || Arc::new(ExprKind::Constant(Value::I64(1)).to_expr_nopos());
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
                && Path::basename(&r.name.0).is_some_and(|n| CLASSES.contains(&n))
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
    let mut found = matches!(t, Type::Param(n) if &**n == name)
        || matches!(t, Type::TVar(tv) if &*tv.name == name);
    if let Type::Fn(ft) = t {
        found |= ft.bounds.iter().any(|(_, b)| names(b, name));
    }
    t.for_each_child(&mut |c| found |= names(c, name));
    found
}

/// The variables `l` declares that its signature holds: one a parameter,
/// the return or the throws names, or the bound of one held.
fn held_constraints(l: &LambdaExpr) -> Arc<[(ArcStr, Type)]> {
    let written = || {
        let args = l.args.iter().filter_map(|a| a.constraint.as_ref());
        args.chain(l.vargs.iter().flatten()).chain(&l.rtype).chain(&l.throws)
    };
    let name = |i: usize| &*l.constraints[i].0;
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

fn bool_arm(b: bool) -> Pattern {
    plain_arm(StructurePattern::literal(Value::Bool(b)))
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

#[cfg(test)]
mod test {
    use crate::tm::{TmVerdict, typemorph_subject};
    use std::time::Duration;

    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn rev1230_22_trait_union_nofun_family_refused_at_right_site() {
        let per = Duration::from_secs(60);
        let prog = "{ let a = 1; let b = 2; let c = 3; (a, b, c) }";
        let rep = typemorph_subject(prog, per, 4).await.unwrap();
        assert_eq!(rep.base, TmVerdict::Accept, "{prog}");
        let hits: Vec<_> = rep
            .rejects
            .iter()
            .filter(|p| p.id.starts_with("trait-union-nofun#"))
            .collect();
        assert!(
            hits.len() >= 2,
            "expected both user-trait and Display trait-union-nofun probes, got {hits:?}"
        );
        for p in &hits {
            assert!(p.verdict.is_none(), "trait-union-nofun probe failed: {p:?}");
        }
    }

    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn shared_var_accepts_struct_field_refusal() {
        let per = Duration::from_secs(60);
        let prog = "{ let h = |s| { let f = |x: i64| s.a; f(s) } + s.b; let g = |x: i64| h(never()); g(3) }";
        let rep = typemorph_subject(prog, per, 8).await.unwrap();
        assert_eq!(rep.base, TmVerdict::Accept, "{prog}");
        let hits: Vec<_> =
            rep.rejects.iter().filter(|p| p.id.starts_with("shared-var#")).collect();
        assert!(!hits.is_empty(), "expected shared-var probe on {prog}");
        for p in &hits {
            assert!(p.verdict.is_none(), "shared-var probe failed: {p:?}");
        }
    }

    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn abstract_param_tracks_destructured_earlier_let() {
        let per = Duration::from_secs(60);
        let prog = concat!(
            "{ let mut { n: v6 } = select (cast<i64>(i32:-1)$ + 0, -1) ",
            "{ (0, v) => { n: v }, (a, b) => { n: a * b } }; ",
            "let v8 = m0::mkb(v6); let v9 = v6 * 42; (v8, v9) }\n",
            "// file-v1: m0.gx\n",
            "type B<'a: Ordered> = Abstract<'a>;\n",
            "let mkb = |x| B(x)\n"
        );
        let rep = typemorph_subject(prog, per, 8).await.unwrap();
        assert_eq!(rep.base, TmVerdict::Accept, "{prog}");
        let hits: Vec<_> =
            rep.rejects.iter().filter(|p| p.id.starts_with("abstract-param#")).collect();
        assert!(!hits.is_empty(), "expected abstract-param probe on {prog}");
        for p in &hits {
            assert!(p.verdict.is_none(), "abstract-param probe failed: {p:?}");
        }
    }
}
