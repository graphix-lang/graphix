use super::{
    Lambda, LambdaBinding,
    def::{DefOrigin, LambdaDef},
    table::{Captured, DefTable, Tables},
};
use crate::{
    ApplyView, BindId, BindMode, CFlag, CompileCtx, LambdaId, Node, NodeView, Scope,
    SourcePosition, TypArc, bailat,
    env::{Env, Lexical},
    expr::{At, Expr, ExprId, ModPath, WrittenPath},
    fusion,
    ide::{HeldSpan, ModuleRefSite},
    node::{Nop, compiler::compile, error::RaiseProbe, solving},
    typ::{
        FnArgType, FnType, RewriteMemo, RigidGroup, RigidGroupId, RigidRef, SchemeGraph,
        SchemeRemapMap, TVar, TraitId, Type, TypeMismatch, bounds,
        tvar::{AtLevel, Declaring, Level, current_level},
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use netidx_core::path::Path;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::sync::Arc as SArc;

/// A definition's gate: its body checks once, over a `Nop` per declared
/// argument, raising to a faux catch that collects its throws. Its
/// declared tvars are rigid (the body must be well-typed for any 'a;
/// anonymous '_N inference cells stay bindable) and a self-call knots to
/// its own cells (`CompileCtx::rec_defs`). Every path leaves by `close`.
struct DefGate {
    def: LambdaId,
    depth: u32,
    _at: AtLevel,
    sig: TypArc<FnType>,
    rigid_sig: TypArc<FnType>,
    rigid_group: Option<(RigidGroupId, LPooled<Vec<TVar>>)>,
    faux: RaiseProbe,
    args: LPooled<Vec<Node>>,
    scope: Scope,
    _declaring: Declaring,
    /// Each variable the definition writes that is its own, in its header
    /// or bare in its signature: one of a definition around it is that
    /// definition's.
    declared: LPooled<Vec<TVar>>,
    closing: Closing,
    pre_checked: LPooled<AHashSet<BindId>>,
    ide_bind_mark: usize,
    ide_field_ref_mark: usize,
    ide_held_mark: usize,
}

/// How a definition's check by bounds closes.
#[derive(Clone, Copy)]
enum Closing {
    /// An unnamed lambda: checked at the level around it, as any expression
    /// there.
    Inline { mark: bounds::ScopeMark },
    /// A named definition: the cells the check met since `mark` are fixed,
    /// all but its signature's, which are the scheme's.
    Scheme { mark: bounds::ScopeMark },
}

/// Whether `t` declares any non-generated type variable owned by `level`.
pub(in crate::node) fn has_declared_tvar(t: &Type, level: Level) -> bool {
    let mut named: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    match t {
        Type::Fn(ft) => ft.collect_tvars_through_bounds(&mut named),
        t => t.collect_tvars(&mut named),
    }
    named.retain(|name, _| !name.starts_with('_'));
    named.values().any(|tv| tv.level() == level)
}

fn check_open_capture_ids(
    ctx: &mut CompileCtx,
    def: &LambdaDef,
    ids: &[BindId],
    own_ids: &[BindId],
    around: Level,
) -> Result<Option<(BindId, CompactString)>> {
    let depth = around.depth();
    let mut candidates: SmallVec<[(BindId, CompactString, Type); 4]> = SmallVec::new();
    let mut written_hit: Option<(BindId, CompactString)> = None;
    for id in ids.iter().copied() {
        if !own_ids.contains(&id)
            && let Some(bind) = ctx.env.by_id.get(&id)
        {
            let bind_name = crate::node::exprs::display_bind_name(&bind.name);
            let typ = crate::node::bind::active_rec_sig(ctx, &bind.typ)
                .unwrap_or_else(|| bind.typ.clone());
            // CR claude for claude: [bug/low] A name an annotated destructuring
            // `let mut` binds keeps an open cell, bounded above and below by its
            // part of the annotation, so once it is written a generic function
            // cannot capture it, and is told to annotate what is annotated. A
            // single annotated name has the written type itself and is
            // captured. Count a cell whose bounds meet as decided, or give the
            // name its part as its type. probe:
            // design/review-2026-12-26/repro/fix27-h-02-annotated-destructure-capture.gx
            // (fix27-h-02)
            if bounds::has_open_cell_at_or_below(&typ, depth) {
                if ctx.var_written(id)
                    && !matches!(bind.binder, Some(crate::env::Binder::SeqTrigger))
                {
                    written_hit = Some((id, bind_name));
                    break;
                }
                candidates.push((id, bind_name, typ));
            }
        }
    }
    if let Some(hit) = written_hit {
        return Ok(Some(hit));
    }
    if candidates.is_empty() {
        return Ok(None);
    }
    let mut need_full: SmallVec<[(BindId, CompactString, Type); 4]> = SmallVec::new();
    for (id, name, typ) in candidates {
        match solving(|s| s.can_settle_captured_fast(&typ, depth)) {
            Some(true) => (),
            Some(false) => return Ok(Some((id, name))),
            None => need_full.push((id, name, typ)),
        }
    }
    if need_full.is_empty() {
        return Ok(None);
    }
    // CR claude for claude: [perf/medium] This set is built again for every named
    // function that captures an unannotated binding, `let a = 7; let f = |x| x + a`
    // included, and building it walks every cell of the solver and the type of every
    // binding of every enclosing scope. The check is quadratic in such functions: 1600
    // of them take 3.2 s and 3200 take 11.9 s in the debug build, against 0.37 s and
    // 0.74 s with the captured bindings annotated. A helper closure over a local `let`
    // inside each of 3200 functions takes 4.8 s against 0.76 s. There are two
    // whole-solver walks per function: `collect_open_negative_cells_with` here (30 of
    // 40 stack samples), and `waiting_cells_with` from the default mark inside
    // `try_settle_captured` (8 of 40), so removing only the first leaves the check
    // quadratic. `can_settle_captured_fast` already asks an index kept as bounds are
    // added (`neg_owners`) for the part that comes from lower bounds. Keep the
    // bindings' types in such an index as they are declared, and have
    // `try_settle_captured` answer both questions, whether a cell is in a negative
    // position and whether it still waits, for the cells the capture's inflow reaches
    // rather than for the whole solver. Probe:
    // design/review-2026-12-26/repro/c-bind-capture-quadratic.py. (c-bind-02)
    let mut written_cells: LPooled<AHashSet<usize>> = LPooled::take();
    let extra_types = Path::dirnames(&def.scope.lexical.0)
        .filter_map(|dir| def.env.binds.get(dir))
        .flat_map(|binds| binds.into_iter())
        .filter(|(_, id)| !own_ids.contains(id))
        .filter_map(|(_, id)| ctx.env.by_id.get(id))
        .map(|b| &b.typ)
        .filter(|t| !t.is_tvar_free());
    solving(|s| {
        s.collect_open_negative_cells_with(depth, extra_types, &mut written_cells)
    });
    for (id, name, typ) in need_full {
        let settled =
            solving(|s| s.try_settle_captured(&ctx.env, &typ, depth, &written_cells))?;
        if !settled {
            return Ok(Some((id, name)));
        }
    }
    Ok(None)
}

fn free_capture_ids(ctx: &mut CompileCtx, def: &LambdaDef) -> LPooled<Vec<BindId>> {
    let Some(body) = def.origin.body_expr() else { return LPooled::take() };
    let replace = matches!(
        &def.origin,
        DefOrigin::Source { flags, .. } if flags.contains(CFlag::ReplaceImports)
    );
    ctx.with_restored(def.env.clone(), |ctx| {
        crate::node::writes::free_binds(
            &ctx.env,
            &def.scope.lexical,
            &def.argspec,
            body,
            replace,
        )
    })
}

/// If `def` (a source expression lambda) captures an outer binding (excluding
/// `own_ids`) whose type holds an open non-generic cell at `around` or
/// shallower that cannot be settled immediately, return that binding's name.
// XCR gemini for claude: [bug/critical] `open_outer_capture` runs
// `writes::free_binds` (`EnvFreeRefs`) on the unlowered `ExprKind::Seq` AST
// using the real module/glob resolver, while `expr/seq/rewrite.rs` lowers
// `on`/`seq`/`seqq` with its ad-hoc `LocalScope`. Wherever `LocalScope` fails
// to see an inner binding that `EnvFreeRefs` resolves — `mod m dynamic`
// (`x-scoping-06`) or `use a::a; use a::*;` / glob-through-glob (`fix27-f-02`)
// — `open_outer_capture` omits the outer open `let mut` and allows `DefGate` to
// generalize the function, then `rewrite.rs` captures the outer `let mut` as a
// sample (`#on_acc = p ~! acc`). `DefGate::close` seals the return type before
// a later widening write (`acc <- t ~ {a: [4702111234474983745]}`), causing
// native JIT code to dereference `0x4141414141414141` as an `ArcStr` pointer
// and die with SIGSEGV (exit -11) while `--check` passes and `--no-fusion`
// runs. Unify `expr/seq/rewrite.rs` with the compiler's own `use`/module
// resolution (or re-check captures on the lowered AST before generalizing).
// See (fix27-f-02), (x-scoping-06). (rev1228g-01)
// 2026-12-28 gemini: Pinned by
// rev1228g_01_dynamic_mod_glob_in_on_and_seq_lambda_no_unsound_capture,
// rev1228g_01_self_alias_glob_in_on_seq_seqq_lambda,
// rev1228g_01_glob_through_glob_in_on_seq_seqq_lambda,
// rev1228g_01_explicit_generic_on_lambda_capturing_open_mut_via_alias_refused,
// and
// rev1228g_01_unannotated_on_lambda_capturing_open_mut_via_self_alias_widens_safely.
pub(in crate::node) fn open_outer_capture(
    ctx: &mut CompileCtx,
    def: &LambdaDef,
    own_ids: &[BindId],
    around: Level,
) -> Result<Option<(BindId, CompactString)>> {
    let ids = free_capture_ids(ctx, def);
    check_open_capture_ids(ctx, def, &ids, own_ids, around)
}

impl DefGate {
    fn open(
        ctx: &mut CompileCtx,
        def: &LambdaDef,
        binding: LambdaBinding,
        eta: bool,
        around: Level,
        spec: &Expr,
    ) -> Result<Self> {
        let sig = def.sig();
        let mut named: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
        sig.collect_tvars_through_bounds(&mut named);
        named.retain(|name, _| !name.starts_with('_'));
        let declared: LPooled<Vec<TVar>> =
            named.values().filter(|tv| tv.level() == def.level).cloned().collect();
        if binding != LambdaBinding::Named && !eta && !declared.is_empty() {
            let first = declared.iter().map(|tv| tv.name.as_str()).min().unwrap();
            let (kind_an, kind_on) = match binding {
                LambdaBinding::Mutable => ("a `let mut` binding", "a `let mut` binding"),
                LambdaBinding::Unnamed | LambdaBinding::Named => {
                    ("an unnamed lambda", "an unnamed lambda")
                }
            };
            if let Some(param) = first.strip_prefix('#') {
                bailat!(
                    spec,
                    "{kind_an} cannot be generic (trait bound on parameter \
                     `{param}`): bind the lambda with `let`, or write a concrete type"
                );
            }
            bailat!(
                spec,
                "a type variable ('{first}) on {kind_on} cannot be generalized: \
                 bind the lambda with `let`, or drop the type variable"
            );
        }
        let binding_names = binding == LambdaBinding::Named;
        let mut pre_checked: LPooled<AHashSet<BindId>> = LPooled::take();
        if binding_names && !eta {
            let ids = free_capture_ids(ctx, def);
            if let Some((cap_id, cap)) =
                check_open_capture_ids(ctx, def, &ids, &[], around)?
            {
                let cap = solving(|s| s.mono_capture_cap(cap_id)).unwrap_or(cap);
                bailat!(
                    spec,
                    "a generic function cannot capture `{cap}` whose type is not yet \
                     decided: annotate `{cap}` where it is bound"
                );
            }
            pre_checked.extend(ids.iter().copied());
        }
        let mark = solving(|s| s.mark());
        let closing = match binding_names {
            true => Closing::Scheme { mark },
            false => Closing::Inline { mark },
        };
        let at = match closing {
            Closing::Inline { .. } => {
                sig.claim(around);
                AtLevel::enter(around)
            }
            Closing::Scheme { .. } => AtLevel::enter(def.level),
        };
        let (faux, scope) = RaiseProbe::open(ctx, &def.scope);
        let mut seen = crate::typ::PinnedNodeSet::new();
        for tv in named.values() {
            Type::TVar(tv.clone()).seed_names_seen(&ctx.env, &mut seen);
        }
        sig.for_each_type(&mut |t| {
            let _ = bounds::bounded_by_names(&ctx.env, t);
        });
        let mut rigid_vars: LPooled<Vec<TVar>> = named.values().cloned().collect();
        rigid_vars.sort_by(|a, b| a.name.cmp(&b.name));
        let (rigid_sig, rigid_group, rigid_pairs) = if rigid_vars.is_empty() {
            (sig.clone(), None, SmallVec::<[(RigidRef, TVar); 4]>::new())
        } else {
            let built = RigidGroup::from_tvars(&rigid_vars, None, true, 0);
            let rigid_sig = sig
                .replace_cells(&built.map)
                .map(TypArc::new)
                .unwrap_or_else(|| sig.clone());
            let pairs: SmallVec<[(RigidRef, TVar); 4]> = built
                .rigids
                .iter()
                .zip(built.vars.iter())
                .map(|(r, tv)| (r.clone(), tv.clone()))
                .collect();
            (rigid_sig, Some((built.id, built.vars)), pairs)
        };
        let args = rigid_sig.args.iter().map(|at| Nop::new(at.typ.clone())).collect();
        let declaring = Declaring::enter_with_tvars(rigid_pairs);
        ctx.rec_defs.insert(def.id, rigid_sig.clone());
        ctx.def_gate_depth += 1;
        let (mut ide_bind_mark, mut ide_field_ref_mark, mut ide_held_mark) = (0, 0, 0);
        ctx.env.with_ide(|ide| {
            ide_bind_mark = ide.binds.len();
            ide_field_ref_mark = ide.field_refs.len();
            ide_held_mark = ide.held.len();
        });
        Ok(Self {
            def: def.id,
            depth: def.level.depth(),
            _at: at,
            sig: sig.clone(),
            rigid_sig,
            rigid_group,
            faux,
            args,
            scope,
            _declaring: declaring,
            declared,
            closing,
            pre_checked,
            ide_bind_mark,
            ide_field_ref_mark,
            ide_held_mark,
        })
    }

    /// What the body raised.
    fn thrown(&self, ctx: &CompileCtx) -> Type {
        self.faux.raised(ctx)
    }

    /// Close the definition: a named definition generalizes and seals to its
    /// immutable scheme; an unnamed lambda tracks its inline cells; both
    /// unskolemize their rigid group back onto the definition's `TVar`s.
    fn close(
        self,
        ctx: &mut CompileCtx,
        def: &LambdaDef,
        checked: &mut Option<DefTable>,
        spec: &Expr,
        body_ok: bool,
    ) -> Result<Option<TypArc<FnType>>> {
        ctx.def_gate_depth -= 1;
        let mut closed = Ok(());
        let orig_sig = Type::Fn(self.sig.clone());
        let unskolem =
            self.rigid_group.as_ref().map(|(gid, vars)| (*gid, vars.as_slice()));
        let mut unsk_graphs: LPooled<SchemeRemapMap> = LPooled::take();
        let mut held_cells: SmallVec<[TVar; 2]> = SmallVec::new();
        match self.closing {
            Closing::Inline { mark } => {
                solving(|s| {
                    if let Some((gid, vars)) = unskolem {
                        s.flush_rigid_sinks(gid, vars);
                        s.unskolemize_since_with_graphs(
                            mark,
                            gid,
                            vars,
                            &[&orig_sig],
                            &mut unsk_graphs,
                        );
                    }
                    for v in bounds::cells_in(&orig_sig) {
                        if !v.level().is_generic() {
                            s.track(&v);
                        }
                    }
                });
            }
            Closing::Scheme { mark } => {
                if ctx.env.ide.is_lsp() {
                    self.collect_held(&mut held_cells);
                }
                let sig = Type::Fn(self.rigid_sig.clone());
                let unsk_with_orig =
                    unskolem.map(|(gid, vars)| (gid, vars, Some(&orig_sig)));
                closed = solving(|s| {
                    s.generalize_closing_with_graphs(
                        &ctx.env,
                        &sig,
                        self.depth - 1,
                        mark,
                        unsk_with_orig,
                        Some(&mut unsk_graphs),
                    )
                })
                .at(spec);
                for tv in self.declared.iter() {
                    solving(|s| s.own(tv));
                }
            }
        }
        let mut updated_sig = None;
        if let Some((gid, vars)) = unskolem {
            let mut memo = RewriteMemo::new();
            if let Some(u) =
                self.sig.unskolemize_memo(gid, vars, &mut unsk_graphs, &mut memo)
            {
                updated_sig = Some(TypArc::new(u));
            }
            if let Some(table) = checked.as_mut() {
                table.unskolemize(gid, vars, &mut unsk_graphs);
            }
            def.unskolemize_held(ctx, gid, vars, &mut unsk_graphs);
            let (bind_mark, field_ref_mark, held_mark) =
                (self.ide_bind_mark, self.ide_field_ref_mark, self.ide_held_mark);
            ctx.env.with_ide(|ide| {
                for b in ide.binds.iter_mut().skip(bind_mark) {
                    if let Some(u) =
                        b.typ.unskolemize_memo(gid, vars, &mut unsk_graphs, &mut memo)
                    {
                        b.typ = u;
                    }
                }
                for f in ide.field_refs.iter_mut().skip(field_ref_mark) {
                    if let Some(u) =
                        f.typ.unskolemize_memo(gid, vars, &mut unsk_graphs, &mut memo)
                    {
                        f.typ = u;
                    }
                }
                for h in ide.held.iter_mut().skip(held_mark) {
                    for c in h.cells.iter_mut() {
                        if let Some(u) =
                            c.unskolemize_memo(gid, vars, &mut unsk_graphs, &mut memo)
                        {
                            *c = u;
                        }
                    }
                }
            });
        }
        if let Closing::Scheme { mark } = self.closing
            && body_ok
            && closed.is_ok()
        {
            let unsk_sig = updated_sig.as_ref().unwrap_or(&self.sig);
            let mut sealed = SchemeGraph::seal_closing(
                &Type::Fn(unsk_sig.clone()),
                Some(self.depth - 1),
            );
            let sealed_changed = !sealed.map.is_empty() || !sealed.graphs.is_empty();
            if sealed_changed {
                let sealed_ft = match &sealed.typ {
                    Type::Fn(ft) => ft.clone(),
                    _ => unreachable!("sealing a FnType"),
                };
                def.set_sealed_typ(sealed_ft.clone());
                solving(|s| {
                    s.seal_since(mark, &sealed.map, &mut sealed.graphs, &[]);
                });
                if let Some(table) = checked.as_mut() {
                    table.seal(&sealed.map, &mut sealed.graphs);
                }
                def.seal_held(ctx, &sealed.map, &mut sealed.graphs);
                let (bind_mark, field_ref_mark, held_mark) =
                    (self.ide_bind_mark, self.ide_field_ref_mark, self.ide_held_mark);
                ctx.env.with_ide(|ide| {
                    let mut memo = RewriteMemo::new();
                    for b in ide.binds.iter_mut().skip(bind_mark) {
                        if let Some(u) = b.typ.seal_with_memo(
                            &sealed.map,
                            &mut sealed.graphs,
                            &mut memo,
                        ) {
                            b.typ = u;
                        }
                    }
                    for f in ide.field_refs.iter_mut().skip(field_ref_mark) {
                        if let Some(u) = f.typ.seal_with_memo(
                            &sealed.map,
                            &mut sealed.graphs,
                            &mut memo,
                        ) {
                            f.typ = u;
                        }
                    }
                    for h in ide.held.iter_mut().skip(held_mark) {
                        for c in h.cells.iter_mut() {
                            if let Some(u) = c.seal_with_memo(
                                &sealed.map,
                                &mut sealed.graphs,
                                &mut memo,
                            ) {
                                *c = u;
                            }
                        }
                    }
                });
                updated_sig = Some(sealed_ft);
            } else if let Some(ref ft) = updated_sig {
                def.set_sealed_typ(ft.clone());
            }
            if !held_cells.is_empty() {
                let mut sealed_held: SmallVec<[Type; 2]> =
                    SmallVec::with_capacity(held_cells.len());
                for c in held_cells.drain(..) {
                    let ty = match sealed.map.get(&c.cell_addr()) {
                        Some(Type::Scheme(sr)) => {
                            Type::Scheme(sr.renamed(c.name.clone()))
                        }
                        Some(other) => other.clone(),
                        None => Type::TVar(c),
                    };
                    sealed_held.push(ty);
                }
                ctx.env.with_ide(|ide| {
                    if let Some(end) = spec.end.get() {
                        ide.held.push(HeldSpan {
                            ori: spec.ori.clone(),
                            pos: spec.pos,
                            end,
                            cells: sealed_held,
                        })
                    }
                });
            }
        } else if let Some(ref ft) = updated_sig {
            def.set_sealed_typ(ft.clone());
        } else if !held_cells.is_empty() {
            let cells = held_cells.drain(..).map(Type::TVar).collect();
            ctx.env.with_ide(|ide| {
                if let Some(end) = spec.end.get() {
                    ide.held.push(HeldSpan {
                        ori: spec.ori.clone(),
                        pos: spec.pos,
                        end,
                        cells,
                    })
                }
            });
        }
        ctx.rec_defs.remove(&self.def);
        self.faux.close(ctx);
        closed.map(|()| updated_sig)
    }

    /// Collect the quantifiers the close is about to generalize, which a type
    /// shown in the definition's text holds as its own.
    fn collect_held(&self, cells: &mut SmallVec<[TVar; 2]>) {
        // CR claude for claude: [bug/medium] Only the header's quantifiers are held for
        // the types shown inside the body, so a parameter left open without a header
        // (`|x|`, or `|x: 'a|`) is unknown to `Type::read_off` there: it finds nothing
        // flowing into the cell and reads it as `_`, the type with no values. In `|x| {
        // let y = x; let z = (y, 1); z }` a hover shows `x: _`, `y: _` and `z: (_,
        // i64)`, while the function itself shows `fn(x: 'a) -> ('a, i64)`; in `|f, x| {
        // let r = f(x); .. }` it shows `r: _`. With a header the locals read `'a` and
        // `('a, i64)`. Hold the signature's inferred variables too, those a parameter's
        // uses make (`r`) included, each under the letter the function's own hover
        // gives it: `name_auto_variables` skips a held cell, so one held as it is would
        // print its generated name. Pin a hover of a parameter and of a local in a
        // lambda with no header. probe:
        // design/review-2026-12-26/repro/t-keys-body-hover-nothing.gx (driver
        // t-keys-hover.py) (t-keys-01)
        self.sig.each_quantifier(|name, tv| {
            if let Some(c) = tv.open_cell()
                && !c.level().is_generic()
                && c.level().depth() >= self.depth
            {
                cells.push(c.renamed(name.clone()))
            }
        });
    }
}

/// Whether a lambda compiled in `scope` is in a method's value outside
/// every lambda's body: what its signature leaves out is its trait's.
pub(super) fn method_value(scope: &Scope) -> bool {
    Path::parts(&*scope.lexical)
        .filter(|p| crate::is_fn_block(p) || crate::is_method_block(p))
        .last()
        .is_some_and(crate::is_method_block)
}

/// The refusal of a body whose type the written return would hold were
/// its variables open: each call picks those, a type narrower than a
/// bound included. Told as the annotation that fixes it.
pub(super) fn picked_return(
    env: &Env,
    rtype: &Type,
    body: &Type,
    e: anyhow::Error,
) -> anyhow::Error {
    if e.downcast_ref::<TypeMismatch>().is_none() {
        return e;
    }
    let mut rigids: LPooled<Vec<RigidRef>> = LPooled::take();
    rtype.collect_rigids(&mut rigids);
    let mut picked: LPooled<Vec<RigidRef>> =
        rigids.drain(..).filter(|r| !r.generated()).collect();
    if picked.is_empty()
        || !rtype
            .open_rigids(None)
            .reset_tvars()
            .decided_holds(env, body)
            .unwrap_or(false)
    {
        return e;
    }
    picked.sort_by(|a, b| a.name().cmp(b.name()));
    crate::format_with_flags(crate::PrintFlag::ReplacePrims, || {
        use std::fmt::Write;
        let mut vars = CompactString::new("");
        for (i, r) in picked.iter().enumerate() {
            let sep = match i {
                0 => "",
                i if i + 1 == picked.len() => " and ",
                _ => ", ",
            };
            let _ = write!(vars, "{sep}{r}");
        }
        let s = if picked.len() == 1 { "" } else { "s" };
        // CR claude for claude: [bug/low] `written_form` gives a declared variable its
        // source name even where the signature shadows it. In `let f = |y: 'a| { let g
        // = 'a: Any |x: 'a| -> Array<'a> [y]; g(1) }` the body's `'a` is f's, and the
        // refusal ends "drop `-> Array<'a>`, or write the body's type, `-> Array<'a>`":
        // the annotation already there, offered as its own fix, and `'a` for a variable
        // the same message has just called `'a1`. The shadowing variable need not be in
        // the return: with g `'a: Any, 'b: Any |x: 'a, z: 'b| -> Array<'b> [y]` the
        // advice is `-> Array<'a>`, and writing that is refused with the same advice
        // again. Offer no form where the body's type holds a declared variable that is
        // not one of the signature's but shares a name with one, so the message says
        // only to drop the return, or to rename one of the two. `picked` holds the
        // return's variables alone, so pass the whole signature (the caller in
        // instance.rs has it as `self.typ`). `written_form_with` cannot express this:
        // its callback's `None` means the variable's own name. probe:
        // design/review-2026-12-26/repro/t-tvar-b-picked-return-shadowed.gx
        // (t-tvar-b-02)
        let fix = match body.written_form(&mut |_| None) {
            Some(t) => {
                format_compact!("drop `-> {rtype}`, or write the body's type, `-> {t}`")
            }
            None => format_compact!("drop `-> {rtype}`, or write the body's type"),
        };
        anyhow!(
            "{e}: a call picks {vars}, and the body's value need not be of the type{s} \
             it picks; {fix}"
        )
    })
}

fn capture_id(
    id: BindId,
    outer: &Lexical,
    checked: &Env,
    captures: &mut AHashSet<(ModPath, CompactString)>,
) {
    if let Some(b) = checked.by_id.get(&id)
        && outer.binds.get(&b.scope).and_then(|bs| bs.get(&b.name)) == Some(&id)
    {
        captures.insert((b.scope.clone(), b.name.clone()));
    }
}

/// The methods of the impls of every trait `captures` names a dispatcher
/// or the anchor of, or names as a bound in a type, which a call through
/// it may reach once the impl is given back.
fn capture_impls(
    def: &LambdaDef,
    checked: &Env,
    captures: &mut AHashSet<(ModPath, CompactString)>,
) {
    let mut traits: LPooled<AHashSet<TraitId>> = LPooled::take();
    let mut cells = crate::typ::PinnedNodeSet::new();
    let mut bounds: SmallVec<[TraitId; 2]> = SmallVec::new();
    for (scope, name) in captures.iter() {
        let id = def.env.binds.get(scope).and_then(|bs| bs.get(name));
        traits.extend(id.and_then(|id| checked.trait_of_binding(*id, name)));
        if let Some(b) = id.and_then(|id| checked.by_id.get(id)) {
            b.typ.named_traits(&mut cells, &mut bounds)
        }
    }
    traits.extend(bounds);
    let mut found: LPooled<Vec<(ModPath, CompactString)>> = LPooled::take();
    for t in traits.drain() {
        checked.impl_bindings(t, &def.env, &def.scope.lexical, &mut |s, n| {
            found.push((s.clone(), n.clone()))
        })
    }
    captures.extend(found.drain(..))
}

pub(super) fn capture_names(
    node: &Node,
    outer: &Lexical,
    checked: &Env,
    captures: &mut AHashSet<(ModPath, CompactString)>,
) {
    let mut add = |id| capture_id(id, outer, checked, captures);
    match node.view() {
        NodeView::Ref(r) => add(r.id),
        NodeView::Connect(c) => add(c.id),
        NodeView::ConnectDeref(c) => add(c.src_id),
        NodeView::Lambda(l) => {
            if let Some(d) = l.def_value().downcast_ref::<LambdaDef>() {
                d.captured_ids(&mut add);
            }
        }
        _ => (),
    }
}

/// The definition's check of its labeled defaults, under the gate:
/// each default compiles in the def's scope and must fit its parameter.
/// Against a declared tvar it must fit the tvar's constraints, not the
/// variable, since a default is allowed to instantiate the variable at
/// a site that omits the argument (`callsite::defaults`).
/// A default whose type holds an enclosing definition's declared
/// variable fits its parameter whole: a call instantiates no variable of
/// the definitions around it, and an omitting site outside them sees
/// their schemes (`callsite::Judge`).
fn check_defaults(
    ctx: &mut CompileCtx,
    def: &LambdaDef,
    rigid_sig: &FnType,
    scope: &Scope,
    captures: &mut AHashSet<(ModPath, CompactString)>,
    checked: &mut Vec<Node>,
) -> Result<()> {
    let flags = match &def.origin {
        DefOrigin::Source { flags, .. } => {
            let mut flags = *flags;
            flags.remove(CFlag::WarnUnhandled);
            flags
        }
        DefOrigin::Runtime(_) => return Ok(()),
    };
    for (arg, at) in def.argspec.iter().zip(rigid_sig.args.iter()) {
        let Some(expr) = arg.kind.default() else { continue };
        crate::node::traits::impl_outside_defaults(expr)?;
        let (node, res) = ctx.with_restored(def.env.clone(), |ctx| {
            let mut node = def.in_signature(ctx, None, |ctx| {
                compile(ctx, flags, expr.clone(), scope, ExprId::new())
            })?;
            let res = judge_default(ctx, at, &mut node);
            Ok::<_, anyhow::Error>((node, res))
        })?;
        if let Err(e) = res {
            let e = e.at(&node.spec());
            ctx.discard(node);
            return Err(e);
        }
        fusion::for_each_node(&node, &mut |n| {
            capture_names(n, &def.env, &ctx.env, captures);
        });
        checked.push(node);
    }
    Ok(())
}

/// Record an LSP module reference site when `t` names a trait (as a
/// parameter's type or a declared quantifier's bound).
pub(in crate::node) fn record_trait_ref(env: &Env, t: &Type) {
    if !env.ide.is_lsp() {
        return;
    }
    let Type::Ref(tr) = t else { return };
    let Ok(Some(id)) = env.settled_trait_of_ref(tr) else { return };
    let Some(def) = env.trait_def(id) else { return };
    let (Some(pos), Some(ori)) = (tr.pos, &tr.ori) else { return };
    let mut column = pos.column;
    let mut segs: SmallVec<[SourcePosition; 4]> = SmallVec::new();
    for seg in Path::parts(&*tr.name) {
        segs.push(SourcePosition { line: pos.line, column });
        column += seg.chars().count() as i32 + 2;
    }
    env.push_module_reference(ModuleRefSite {
        pos,
        ori: ori.clone(),
        name: tr.name.clone(),
        canonical: def.path.clone(),
        def_ori: None,
        segments: Some(WrittenPath(segs)),
    });
}

/// The default `node` of the parameter `at` checked against it, in the
/// lexical environment the default compiled in.
fn judge_default(ctx: &mut CompileCtx, at: &FnArgType, node: &mut Node) -> Result<()> {
    node.typecheck0(ctx).and_then(|()| {
        let typ = node.typ().clone();
        // the default's own type is what a call that leaves the label out
        // passes: the default's type itself
        if let Some(Type::TVar(default)) = at.kind.own_default()
            && !bounds::bind_default(default, &typ)
        {
            return Err(crate::typ::InfiniteType.into());
        }
        let inst = match typ.has_unbound() {
            true => bounds::instantiate(&typ, current_level()),
            false => typ.clone(),
        };
        // a parameter whose type a call decides takes the default at each
        // call that leaves the label out, and at no other; over a declared
        // variable, some instance of it has to
        match (at.typ.has_rigid(), bounds::var_addrs_in(&at.typ).is_empty()) {
            (true, _) => {
                // CR claude for claude: [bug/medium] `open_rigids(None)` opens the
                // variables of the definitions around this one along with its own, so a
                // default that fits its parameter as written can meet a union of fresh
                // cells and be refused as undecided. `let f = |x: 'a, z: 'c| { let g =
                // |#d: ['a, 'c] = x, y: 'b| (d, y); g(1) }; f(true, 1)` is refused with
                // "bool could go to more than one member of the union ['a, 'c], and
                // nothing has decided which", with no position and no mention of the
                // default, whether or not `g` is called; `x` is an `'a`, `let d: ['a,
                // 'c] = x` checks, and so does `g(#d: x, 1)` where `#d` has no default.
                // Fix: ask first whether the default fits with only this definition's
                // group open (the gate's `rigid_group`; nothing open when it has none),
                // and open the enclosing variables only where it does not. That second
                // step has to stay: the rule is that some instance of the variable
                // takes the default and each call that omits it is checked at its own
                // (Q-G2, 11-20), and `default_of_one_declared_variable_for_another`
                // pins a default that fits only so. Pin the program above. The comment
                // on `check_defaults`, book/src/functions/labeled.md and
                // design/must_reject.md (family 7) still state the older rule, that
                // such a default fits whatever `'a` is, and two of them name a
                // `callsite::Judge` that no longer exists. probe:
                // design/review-2026-12-26/repro/c-lambda-a-default-enclosing-variable.gx
                // (c-lambda-a-02)
                let target = at.typ.open_rigids(None).reset_tvars();
                target.check_contains(&ctx.env, &inst)?;
            }
            (false, false) => (),
            (false, true) => {
                at.typ.check_contains(&ctx.env, &inst)?;
            }
        }
        Ok(())
    })
}

impl Lambda {
    pub(super) fn typecheck0_inner(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let def = self
            .def
            .downcast_ref::<LambdaDef>()
            .ok_or_else(|| anyhow!("failed to unwrap lambda"))?;
        let spec: &Expr = &self.spec;
        crate::defer_written_names(ctx, &Type::Fn(def.sig().clone()), spec)?;
        // Every arg, defaulted labeled ones included, checks as a Nop of
        // its declared type. The defaults are checked first: a call in the
        // body that leaves a label out takes the default its parameter
        // records.
        let mut gate =
            DefGate::open(ctx, def, self.binding, self.eta, self.around, spec)?;
        let mut table = None;
        let mut captures: LPooled<AHashSet<(ModPath, CompactString)>> = LPooled::take();
        let mut defaults: LPooled<Vec<Node>> = LPooled::take();
        let record_binds = matches!(
            &def.origin,
            DefOrigin::Source { flags, .. } if flags.contains(CFlag::CheckOnly)
        );
        let res = check_defaults(
            ctx,
            def,
            &gate.rigid_sig,
            &gate.scope,
            &mut captures,
            &mut defaults,
        );
        let res = res.and_then(|()| {
            def.instantiate(
                &gate.scope,
                ctx,
                &mut gate.args,
                BindMode::Definition,
                ExprId::new(),
            )
            .at(spec)
        });
        let res = res.and_then(|mut f| {
            let ftyp = f.typ().clone();
            // fn-typed params knot like self-calls: a call to `f` unifies
            // against the param's own declared cells (`CompileCtx::def_gate_params`)
            let mut param_knot: LPooled<Vec<BindId>> = LPooled::take();
            if let ApplyView::Lambda(g) = f.view() {
                for (i, pat) in g.args().iter().enumerate() {
                    if let Some(id) = pat.single_bind_id() {
                        ctx.def_gate_params.insert(id, (def.source, i as u32));
                        param_knot.push(id);
                    }
                }
            }
            let res = f.typecheck0(ctx, &mut gate.args).at(spec);
            for id in param_knot.drain(..) {
                ctx.def_gate_params.remove(&id);
            }
            if res.is_ok() {
                def.hold_returned(ctx, &ftyp.rtype);
            }
            if res.is_ok()
                && let ApplyView::Lambda(g) = f.view()
            {
                let (facts, calls) = crate::analysis::def_body_facts(g, &defaults, ctx);
                def.join_facts(facts);
                if let DefOrigin::Source { flags, .. } = &def.origin {
                    crate::node::select::warn_undriven_effect(ctx, *flags, spec, g)?
                }
                let captured = calls
                    .captured
                    .iter()
                    .filter_map(|id| ctx.def_gate_params.get(id).copied())
                    .collect();
                table = Some(DefTable::record(
                    &g.body,
                    g.args(),
                    &g.env,
                    &ctx.env,
                    facts,
                    Box::from(&*calls.own),
                    captured,
                    &mut captures,
                    record_binds,
                ));
                *def.param_calls.lock() = calls;
            }
            ctx.discard_apply(f);
            res?;
            let inferred_throws = gate.thrown(ctx).normalize();
            ftyp.throws.check_contains(&ctx.env, &inferred_throws).at(spec)?;
            if self.binding == LambdaBinding::Named && !self.eta {
                let mut missed: SmallVec<[BindId; 4]> = SmallVec::new();
                for (scope, name) in captures.iter() {
                    if let Some(&id) =
                        def.env.binds.get(scope).and_then(|bs| bs.get(name))
                        && !gate.pre_checked.contains(&id)
                    {
                        missed.push(id);
                    }
                }
                if !missed.is_empty()
                    && let Some((cap_id, cap)) =
                        check_open_capture_ids(ctx, def, &missed, &[], self.around)?
                {
                    let cap = solving(|s| s.mono_capture_cap(cap_id)).unwrap_or(cap);
                    bailat!(
                        spec,
                        "a generic function cannot capture `{cap}` whose type is not yet \
                         decided: annotate `{cap}` where it is bound"
                    );
                }
            }
            Ok(())
        });
        if res.is_ok() {
            def.bound_ids(&ctx.env, &mut |id| {
                capture_id(id, &def.env, &ctx.env, &mut captures)
            });
            capture_impls(def, &ctx.env, &mut captures);
        }
        let mut checked = None;
        if res.is_ok()
            && (table.is_some() || !captures.is_empty() || !defaults.is_empty())
        {
            let mut table = table.unwrap_or_else(|| {
                let mut t = DefTable::default();
                t.facts = *def.facts.lock();
                t
            });
            table.record_defaults(&defaults, &def.env, &ctx.env, record_binds);
            table.captures = captures
                .drain()
                .map(|(scope, name)| Captured::new(&def.scope.lexical, scope, name))
                .collect();
            checked = Some(table);
        }
        for n in defaults.drain(..) {
            ctx.discard(n)
        }
        let closed = gate.close(ctx, def, &mut checked, spec, res.is_ok());
        if let Some(table) = checked {
            def.table.set(Tables { table: SArc::new(table), outer: None })
        }
        res?;
        if let Some(sealed_ft) = closed? {
            self.typ = Type::Fn(sealed_ft);
        }
        Ok(())
    }
}
