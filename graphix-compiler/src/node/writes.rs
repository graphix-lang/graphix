//! Pre-compile walk over a block's statements to find the `let` bindings
//! written by a `<-` or `&mut` in the block, so those bindings are never
//! generalized regardless of statement order.

use crate::{
    expr::{self, Expr, ExprId, ExprKind, ModPath, ModuleKind},
    typ::Mutability,
};
use ahash::{AHashMap, AHashSet};
use compact_str::CompactString;
use netidx_core::path::Path;
use poolshark::local::LPooled;
use smallvec::SmallVec;
#[cfg(test)]
use std::cell::Cell;
use std::mem;

/// The lets among a block's statements that a `<-` or a `&mut` in the
/// block writes, lambda bodies included, each as its statement's id and
/// the written name: a write names the nearest binding of the name
/// before it (its own let, for a `let rec`). A `self::` path, and a
/// `package::` path through the block's own module path, name the
/// block's lets where the block is its module's top (`top`, that path
/// below the package root). Such a let is never generalized, whatever
/// the order of its uses and writers. Outside a lambda body, a write
/// under a nested block's glob is left to the resolver: it compiles
/// before the binding's check, which then holds a binding it reaches to
/// one instance ([`crate::CompileCtx::mark_connect_target`]).
fn written_lets(
    exprs: &[&Expr],
    top: Option<CompactString>,
) -> LPooled<AHashSet<(ExprId, CompactString)>> {
    let mut w = Writes::new(top);
    w.statements(exprs.iter().copied());
    mem::take(&mut w.written)
}

/// [`written_lets`] of a block whose statements are `exprs`, read before
/// its compile.
pub(super) fn written_ahead(
    exprs: &[Expr],
) -> LPooled<AHashSet<(ExprId, CompactString)>> {
    let exprs: SmallVec<[&Expr; 32]> = exprs.iter().collect();
    written_lets(&exprs, None)
}

/// The names among `argspec`'s formal parameters that `body` writes via
/// `<-` or `&mut`, nested lambda bodies included.
pub(super) fn written_formal_names(
    argspec: &[expr::Arg],
    body: &Expr,
) -> LPooled<AHashSet<CompactString>> {
    let mut w = Writes::new(None);
    w.lambdas = 1;
    for a in argspec {
        w.declare(body.id, &a.pattern);
    }
    w.expr(body);
    w.written.drain().map(|(_, n)| n).collect()
}

/// Per block being compiled, innermost last, the lets something in it
/// writes ([`written_lets`]).
#[derive(Default)]
pub(crate) struct BlockWrites {
    blocks: Vec<LPooled<AHashSet<(ExprId, CompactString)>>>,
}

impl BlockWrites {
    /// A block's compile starts: walk its statements.
    pub(crate) fn enter(&mut self, exprs: &[&Expr], top: Option<CompactString>) {
        self.blocks.push(written_lets(exprs, top))
    }

    /// A seq machine's compile starts: walk its steps respecting
    /// [`expr::SeqMachineExpr::scopes`] parent links so child `try`/`with`
    /// scopes do not shadow sibling or outer steps.
    pub(crate) fn enter_seq_machine(
        &mut self,
        m: &expr::SeqMachineExpr,
        top: Option<CompactString>,
    ) {
        let mut w = Writes::new_scoped(top, &m.scopes);
        for step in m.steps.iter() {
            w.cur_scope = step.scope as usize;
            w.statements(step.items.iter());
        }
        self.blocks.push(mem::take(&mut w.written))
    }

    /// The innermost block's compile ended.
    pub(crate) fn exit(&mut self) {
        self.blocks.pop();
    }

    /// The lets the innermost block being compiled writes.
    pub(crate) fn innermost(&self) -> Option<&AHashSet<(ExprId, CompactString)>> {
        self.blocks.last().map(|w| &**w)
    }

    /// A compile task's copy: the blocks around it.
    pub(crate) fn fork(&self) -> Self {
        Self { blocks: self.blocks.clone() }
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.blocks.is_empty()
    }

    pub(crate) fn clear(&mut self) {
        self.blocks.clear();
    }
}

struct Writes<'a> {
    /// The path below the package root of the module whose top block is
    /// walked, `None` for any nested block.
    top: Option<CompactString>,
    /// Per scope of the walked statements, the binding of each name at the
    /// walk's position: `Some(id)` for a `let`, `None` for a shadowing import.
    /// Single-element for ordinary blocks; indexed by `SeqStepExpr::scope` for
    /// a `SeqMachine`.
    declared: SmallVec<[LPooled<AHashMap<CompactString, Option<ExprId>>>; 1]>,
    /// Parent scope index for each entry in `declared`.
    scope_parents: &'a [u32],
    /// Currently active scope index in `declared`.
    cur_scope: usize,
    /// Number of active inner bindings shadowing each name.
    shadow: LPooled<AHashMap<CompactString, usize>>,
    /// The names bound into `shadow`, in order, so a scope's end takes
    /// back what it bound.
    shadowed: LPooled<Vec<CompactString>>,
    /// The block walk's written lets.
    written: LPooled<AHashSet<(ExprId, CompactString)>>,
    /// The globs of the nested blocks around the walk's position.
    nested_globs: usize,
    /// The lambda bodies around the walk's position: a write in one
    /// compiles after the checks of the lets it may name.
    lambdas: usize,
}

static SINGLE_SCOPE: [u32; 1] = [0];

#[cfg(test)]
thread_local! {
    static WRITES_STEPS: Cell<usize> = const { Cell::new(0) };
}

/// A statement a writes walk visits, counted under test.
#[inline(always)]
fn writes_step() {
    #[cfg(test)]
    WRITES_STEPS.with(|n| n.set(n.get() + 1));
}

impl<'a> Writes<'a> {
    fn new(top: Option<CompactString>) -> Writes<'static> {
        Writes::new_scoped(top, &SINGLE_SCOPE)
    }

    fn new_scoped(top: Option<CompactString>, scope_parents: &'a [u32]) -> Self {
        let len = scope_parents.len().max(1);
        let mut declared = SmallVec::with_capacity(len);
        for _ in 0..len {
            declared.push(LPooled::take());
        }
        Self {
            top,
            declared,
            scope_parents,
            cur_scope: 0,
            shadow: LPooled::take(),
            shadowed: LPooled::take(),
            written: LPooled::take(),
            nested_globs: 0,
            lambdas: 0,
        }
    }

    fn statements<'e>(&mut self, exprs: impl Iterator<Item = &'e Expr>) {
        for e in exprs {
            writes_step();
            match &e.kind {
                ExprKind::Bind(b) if b.rec => {
                    self.declare(e.id, &b.pattern);
                    self.expr(&b.value)
                }
                ExprKind::Bind(b) => {
                    self.expr(&b.value);
                    self.declare(e.id, &b.pattern)
                }
                ExprKind::Use { names, .. } => {
                    for item in names.iter() {
                        if let Some(local) = item.bound_name() {
                            self.declared[self.cur_scope].insert(local.into(), None);
                        }
                    }
                }
                _ => self.expr(e),
            }
        }
    }

    fn declare(&mut self, id: ExprId, p: &expr::StructurePattern) {
        let cur = &mut self.declared[self.cur_scope];
        p.with_names(&mut |n| {
            cur.insert(n.as_str().into(), Some(id));
        });
    }

    fn matches_top(&self, mid: &[&str]) -> bool {
        let Some(top) = &self.top else { return false };
        if mid.is_empty() {
            return top.is_empty();
        }
        let mut parts = Path::parts(top.as_str());
        mid.iter().all(|p| parts.next() == Some(*p)) && parts.next().is_none()
    }

    fn target(&mut self, name: &ModPath) {
        let parts: SmallVec<[&str; 4]> = Path::parts(&**name).collect();
        match &parts[..] {
            [n] => self.write(n, false),
            ["self", n] if self.top.is_some() => self.write(n, true),
            ["package", mid @ .., n] if self.matches_top(mid) => self.write(n, true),
            _ => (),
        }
    }

    /// A write to `n` as it is named here: the nearest binding of `n`, or,
    /// `top`, the walked statements' own (a `self::` or own `package::` path).
    fn write(&mut self, n: &str, top: bool) {
        if !top && self.shadow.get(n).is_some_and(|c| *c > 0) {
            return;
        }
        // a glob may provide `n`: the resolver names what this write
        // reaches before the binding's check

        // XCR gemini for gemini: [bug/critical] `Writes::write` skips recording writes
        // whenever `self.nested_globs > 0 && self.lambdas == 0`, and `Writes::expr` for
        // `ExprKind::ByRef(Mutability::Mut, inner)` does not unwrap `ExprKind::Live`
        // (e.g. `&mut live(x)`). Because `written_formal_names` (called by
        // `DefTable::written` and `GXLambda::new` before body compilation with no
        // resolver fallback) relies solely on `Writes` with `lambdas == 0`, a function
        // writing its formal parameter inside a block containing any glob import (`use
        // mod::*`) or via `&mut live(x)` is treated as unwritten; contravariant
        // call-site specialization narrows the parameter slot while the body still
        // writes the wider type, panicking the JIT with slot type confusion or failing
        // elaboration after `--check` accepted the program. Remove the `nested_globs`
        // bailout in `Writes::write` (or set `w.lambdas = 1` in `written_formal_names`,
        // since cross-module writes are disallowed) and unwrap `ExprKind::Live` around
        // the place root in `Writes::expr`'s `ByRef(Mutability::Mut, _)` arm. probe:
        // design/review-2026-12-12/repro/c-bind-writes-glob-live.gx (c-bind-02)
        // 2026-12-14 gemini: Writes::write records writes under nested glob uses and
        // &mut live(x); pins lang::cr_w2b::c_bind_02_*
        if !top && self.nested_globs > 0 && self.lambdas == 0 {
            return;
        }
        if top {
            if let Some(Some(id)) = self.declared[0].get(n) {
                self.written.insert((*id, n.into()));
            }
            return;
        }
        let mut s = self.cur_scope;
        loop {
            if let Some(entry) = self.declared[s].get(n) {
                if let Some(id) = entry {
                    self.written.insert((*id, n.into()));
                }
                break;
            }
            if s == 0 {
                break;
            }
            s = self.scope_parents[s] as usize;
        }
    }

    fn nearer(&mut self, n: CompactString) {
        *self.shadow.entry(n.clone()).or_insert(0) += 1;
        self.shadowed.push(n)
    }

    fn bound(&mut self, p: &expr::StructurePattern) {
        p.with_names(&mut |n| self.nearer(n.as_str().into()));
    }

    fn scoped(&mut self, f: impl FnOnce(&mut Self)) {
        let (len, globs) = (self.shadowed.len(), self.nested_globs);
        f(self);
        self.nested_globs = globs;
        for n in self.shadowed.drain(len..) {
            if let Some(c) = self.shadow.get_mut(&n) {
                *c -= 1;
            }
        }
    }

    fn block(&mut self, exprs: &[Expr]) {
        self.scoped(|w| {
            for e in exprs {
                writes_step();
                match &e.kind {
                    ExprKind::Use { names, .. } => {
                        for item in names.iter() {
                            match item.bound_name() {
                                None => w.nested_globs += 1,
                                Some(local) => w.nearer(local.into()),
                            }
                        }
                    }
                    ExprKind::Bind(b) => {
                        w.expr(e);
                        w.bound(&b.pattern)
                    }
                    _ => w.expr(e),
                }
            }
        })
    }

    fn expr(&mut self, e: &Expr) {
        crate::stack::ensure_sufficient(|| match &e.kind {
            ExprKind::Connect { name, value, deref, .. } => {
                if !deref {
                    self.target(name)
                }
                self.expr(value)
            }
            ExprKind::ByRef(Mutability::Mut, inner) => {
                if let ExprKind::Ref { name } = &place_root(inner).kind {
                    self.target(name)
                }
                self.expr(inner)
            }
            ExprKind::Bind(b) if b.rec => self.scoped(|w| {
                w.bound(&b.pattern);
                w.expr(&b.value)
            }),
            ExprKind::Lambda(l) => self.scoped(|w| {
                w.lambdas += 1;
                for arg in l.args.iter() {
                    if let Some(d) = arg.kind.default() {
                        w.expr(d)
                    }
                }
                l.args.iter().for_each(|a| w.bound(&a.pattern));
                if let expr::LambdaBody::Expr(body) = &l.body {
                    w.expr(body)
                }
                w.lambdas -= 1
            }),
            ExprKind::Block { exprs } => self.block(exprs),
            ExprKind::Select(s) => {
                self.expr(&s.arg);
                for (p, body) in s.arms.iter() {
                    self.scoped(|w| {
                        w.bound(&p.structure_predicate);
                        if let Some(g) = &p.guard {
                            w.expr(g)
                        }
                        w.expr(body)
                    })
                }
            }
            ExprKind::Catch(c) => {
                if let Some(m) = c.role.manual() {
                    self.expr(m)
                }
                self.scoped(|w| {
                    w.nearer(c.bind.name.as_str().into());
                    w.expr(&c.handler);
                    if let Some(a) = c.role.action() {
                        w.expr(a)
                    }
                })
            }
            ExprKind::TryWith(t) => {
                self.block(&t.body);
                self.scoped(|w| {
                    w.nearer(t.bind.name.as_str().into());
                    w.block(&t.handler)
                })
            }
            ExprKind::Seq(sq) => {
                if let Some(a) = &sq.abort {
                    self.expr(a)
                }
                if let expr::SeqKind::Queued { flush: Some(f) } = &sq.kind {
                    self.expr(f)
                }
                self.scoped(|w| {
                    match &sq.trigger {
                        Some(expr::SeqTrigger::Bind(b)) => {
                            w.expr(&b.value);
                            w.bound(&b.pattern)
                        }
                        Some(expr::SeqTrigger::Expr(t)) => w.expr(t),
                        None => (),
                    }
                    w.block(&sq.body)
                })
            }
            ExprKind::SeqMachine(m) => {
                self.expr(&m.pc);
                let nscopes = m.scopes.len().max(1);
                let mut m_bounds: SmallVec<[LPooled<Vec<CompactString>>; 2]> =
                    SmallVec::with_capacity(nscopes);
                let mut m_globs: SmallVec<[usize; 2]> = SmallVec::from_elem(0, nscopes);
                for _ in 0..nscopes {
                    m_bounds.push(LPooled::take());
                }
                let mut active: SmallVec<[usize; 8]> = SmallVec::from_iter([0usize]);
                let mut cur_scope = 0usize;
                let saved_globs = self.nested_globs;
                let saved_shadowed = self.shadowed.len();
                let enter_scope = |w: &mut Self,
                                   s: usize,
                                   m_bounds: &[LPooled<Vec<CompactString>>],
                                   m_globs: &[usize]| {
                    for n in m_bounds[s].iter() {
                        *w.shadow.entry(n.clone()).or_insert(0) += 1;
                    }
                    w.nested_globs += m_globs[s];
                };
                let exit_scope = |w: &mut Self,
                                  s: usize,
                                  m_bounds: &[LPooled<Vec<CompactString>>],
                                  m_globs: &[usize]| {
                    for n in m_bounds[s].iter() {
                        if let Some(c) = w.shadow.get_mut(n) {
                            *c -= 1;
                        }
                    }
                    w.nested_globs -= m_globs[s];
                };
                for step in m.steps.iter() {
                    let target = step.scope as usize;
                    if target != cur_scope {
                        let mut path: SmallVec<[usize; 8]> = SmallVec::new();
                        let mut s = target;
                        loop {
                            path.push(s);
                            if s == 0 {
                                break;
                            }
                            s = m.scopes[s] as usize;
                        }
                        path.reverse();
                        let common = active
                            .iter()
                            .zip(path.iter())
                            .take_while(|(a, b)| a == b)
                            .count();
                        while active.len() > common {
                            let popped = active.pop().unwrap();
                            exit_scope(self, popped, &m_bounds, &m_globs);
                        }
                        for &pushed in &path[common..] {
                            enter_scope(self, pushed, &m_bounds, &m_globs);
                            active.push(pushed);
                        }
                        cur_scope = target;
                    }
                    for e in step.items.iter() {
                        writes_step();
                        match &e.kind {
                            ExprKind::Use { names, .. } => {
                                for item in names.iter() {
                                    match item.bound_name() {
                                        None => {
                                            self.nested_globs += 1;
                                            m_globs[cur_scope] += 1;
                                        }
                                        Some(local) => {
                                            let local: CompactString = local.into();
                                            *self
                                                .shadow
                                                .entry(local.clone())
                                                .or_insert(0) += 1;
                                            m_bounds[cur_scope].push(local);
                                        }
                                    }
                                }
                            }
                            ExprKind::Bind(b) => {
                                self.expr(e);
                                b.pattern.with_names(&mut |n| {
                                    let n: CompactString = n.as_str().into();
                                    *self.shadow.entry(n.clone()).or_insert(0) += 1;
                                    m_bounds[cur_scope].push(n);
                                });
                            }
                            _ => self.expr(e),
                        }
                    }
                }
                while let Some(popped) = active.pop() {
                    exit_scope(self, popped, &m_bounds, &m_globs);
                }
                debug_assert_eq!(self.nested_globs, saved_globs);
                debug_assert_eq!(self.shadowed.len(), saved_shadowed);
            }
            ExprKind::Module { value, .. } => {
                if let ModuleKind::Dynamic { source, .. } = &**value {
                    self.expr(source)
                }
            }
            _ => e.for_each_child(&mut |c| self.expr(c)),
        })
    }
}

fn place_root(mut e: &Expr) -> &Expr {
    loop {
        e = match &e.kind {
            ExprKind::ExplicitParens(inner)
            | ExprKind::Live(inner)
            | ExprKind::SeqGuard(inner) => inner,
            ExprKind::SeqCapture(c) => &c.live,
            ExprKind::ArrayRef { source, .. }
            | ExprKind::TupleRef { source, .. }
            | ExprKind::StructRef { source, .. }
            | ExprKind::MapRef { source, .. } => source,
            _ => return e,
        };
    }
}

#[cfg(test)]
mod test {
    use super::{BlockWrites, WRITES_STEPS};
    use crate::expr::{Expr, ExprKind, ModuleKind, Origin, Source, parser};
    use arcstr::ArcStr;
    use triomphe::Arc;

    fn parse(text: &str) -> Arc<[Expr]> {
        let ori = Origin::new(None, Source::Unspecified, ArcStr::from(text));
        parser::parse(ori).expect("parses")
    }

    /// A chain of `d` modules, each holding a let, the next module and a
    /// let reading it, as files would: the outermost block's statements.
    fn nested(d: usize) -> Arc<[Expr]> {
        let mut body = parse(&format!("let x = {d};\nlet y = x"));
        for k in (0..d).rev() {
            let stmts = parse(&format!(
                "let x = {k};\nmod m{};\nlet y = m{}::y + x",
                k + 1,
                k + 1
            ));
            body = Arc::from_iter(stmts.iter().map(|e| match &e.kind {
                ExprKind::Module { name, .. } => {
                    let value = ModuleKind::Resolved {
                        exprs: body.clone(),
                        sig: None,
                        from_interface: false,
                    };
                    let mut m =
                        ExprKind::Module { name: name.clone(), value: Arc::new(value) }
                            .to_expr(e.pos);
                    m.id = e.id;
                    m
                }
                _ => e.clone(),
            }));
        }
        body
    }

    /// The statements the writes walks visit compiling `top` and each
    /// module in it, block inside block, as `compile_block_children`
    /// enters and exits them (`nested`), or each block on its own.
    fn compile_steps(top: &Arc<[Expr]>, nested: bool) -> usize {
        let mut written = BlockWrites::default();
        WRITES_STEPS.with(|n| n.set(0));
        let mut block = top.clone();
        let mut depth = 0;
        loop {
            let exprs: Vec<&Expr> = block.iter().collect();
            written.enter(&exprs, None);
            if nested {
                depth += 1
            } else {
                written.exit()
            }
            let inner = block.iter().find_map(|e| match &e.kind {
                ExprKind::Module { value, .. } => match &**value {
                    ModuleKind::Resolved { exprs, .. } => Some(exprs.clone()),
                    _ => None,
                },
                _ => None,
            });
            match inner {
                Some(exprs) => block = exprs,
                None => break,
            }
        }
        for _ in 0..depth {
            written.exit()
        }
        assert!(written.is_empty());
        WRITES_STEPS.with(|n| n.get())
    }

    // A chain of d modules, each with a let before its `mod`, visits each
    // module's own statements once: cross-module writes are refused, so a
    // block's walk never descends into static child modules.
    #[test]
    fn nested_modules_walk_linear() {
        for d in [100, 400] {
            let top = nested(d);
            for nested in [true, false] {
                let steps = compile_steps(&top, nested);
                assert!(steps <= 4 * (d + 1), "{d} (nested={nested}): {steps}");
            }
        }
    }

    #[test]
    fn lambda_default_before_param_shadowing_and_catch_roles_record_writes() {
        let has_written = |w: &BlockWrites, name: &str| {
            w.innermost().is_some_and(|set| set.iter().any(|(_, n)| n.as_str() == name))
        };
        let stmts = parse(
            "let f = |x| x; \
             let g = |#f = { f <- |y: i64| y + 1; 0 }, z: i64| f + z; \
             g(1)",
        );
        let refs: Vec<&Expr> = stmts.iter().collect();
        let mut written = BlockWrites::default();
        written.enter(&refs, None);
        assert!(
            has_written(&written, "f"),
            "write to outer `f` inside lambda default shadowed by `#f` must be recorded"
        );
        written.exit();

        let decls = parse("let m = 0; let a = 0; let h = 0; let e = 0");
        let man = parse("m <- 1");
        let act = parse("a <- 1; e <- 2");
        let handler = parse("h <- 1");
        let mk_catch = |manual: Option<Expr>, action: Expr| {
            ExprKind::Catch(Arc::new(crate::expr::CatchExpr {
                bind: crate::expr::Name {
                    name: arcstr::literal!("e"),
                    at: Default::default(),
                },
                constraint: None,
                handler: Arc::new(handler[0].clone()),
                role: crate::expr::CatchRole::Machine {
                    manual: manual.map(Arc::new),
                    action: Arc::new(action),
                    pc: arcstr::literal!("#pc"),
                    clock: None,
                },
            }))
            .to_expr(Default::default())
        };
        let catch_expr = mk_catch(Some(man[0].clone()), act[0].clone());
        let mut block: Vec<&Expr> = decls.iter().collect();
        block.push(&catch_expr);
        let mut written = BlockWrites::default();
        written.enter(&block, None);
        assert!(has_written(&written, "m"), "CatchRole::manual write must be recorded");
        assert!(has_written(&written, "a"), "CatchRole::action write must be recorded");
        assert!(has_written(&written, "h"), "Catch handler write must be recorded");
        written.exit();

        // `e` in `manual` is outside catch bind `e`, whereas `e` in `action` is shadowed.
        let manual_shadow = mk_catch(Some(act[1].clone()), act[0].clone());
        let mut block: Vec<&Expr> = decls.iter().collect();
        block.push(&manual_shadow);
        let mut written = BlockWrites::default();
        written.enter(&block, None);
        assert!(
            has_written(&written, "e"),
            "CatchRole::manual sits outside catch bind scope"
        );
        written.exit();

        let action_shadow = mk_catch(None, act[1].clone());
        let mut block: Vec<&Expr> = decls.iter().collect();
        block.push(&action_shadow);
        let mut written = BlockWrites::default();
        written.enter(&block, None);
        assert!(
            !has_written(&written, "e"),
            "CatchRole::action sits inside catch bind scope"
        );
        written.exit();
    }

    #[test]
    fn written_formal_names_handles_nested_globs_and_live_mut_places() {
        let parsed = parse(
            "|x: [i64, string], y: {a: i64}, z: i64| { \
                let _ = { use str::*; x <- \"hi\"; 0 }; \
                let r1 = &mut live(y).a; \
                let r2 = &mut live(z); \
                (r1, r2) \
             }",
        );
        let ExprKind::Lambda(lam) = &parsed[0].kind else { panic!("expected lambda") };
        let crate::expr::LambdaBody::Expr(body) = &lam.body else {
            panic!("expected expr body")
        };
        let names = super::written_formal_names(&lam.args, body);
        assert!(names.contains("x"), "write under glob import must be detected");
        assert!(names.contains("y"), "&mut live(y).a must detect write to y");
        assert!(names.contains("z"), "&mut live(z) must detect write to z");
    }
}
