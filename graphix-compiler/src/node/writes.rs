//! Free variable and connect reference walk over a lambda's defaults and body.

use crate::expr::{self, Expr, ExprKind, ModPath, ModuleKind};
use ahash::AHashMap;
use compact_str::CompactString;
use netidx_core::path::Path;
use poolshark::local::LPooled;
use smallvec::SmallVec;

/// Free variable and connect references in a lambda's default expressions and
/// body, respecting all inner lexical bindings and shadowing.
pub(crate) fn free_refs(argspec: &[expr::Arg], body: &Expr) -> LPooled<Vec<ModPath>> {
    let mut w = FreeRefs::new();
    for a in argspec {
        if let Some(d) = a.kind.default() {
            w.expr(d);
        }
    }
    for a in argspec {
        w.bound(&a.pattern);
    }
    w.expr(body);
    w.refs
}

struct FreeRefs {
    /// Number of active inner bindings shadowing each name.
    shadow: LPooled<AHashMap<CompactString, usize>>,
    /// The names bound into `shadow`, in order, so a scope's end takes
    /// back what it bound.
    shadowed: LPooled<Vec<CompactString>>,
    /// Unshadowed `Ref` and `Connect` targets met during the walk.
    refs: LPooled<Vec<ModPath>>,
}

impl FreeRefs {
    fn new() -> Self {
        Self { shadow: LPooled::take(), shadowed: LPooled::take(), refs: LPooled::take() }
    }

    fn nearer(&mut self, n: CompactString) {
        *self.shadow.entry(n.clone()).or_insert(0) += 1;
        self.shadowed.push(n)
    }

    fn bound(&mut self, p: &expr::StructurePattern) {
        p.with_names(&mut |n| self.nearer(n.as_str().into()));
    }

    fn scoped(&mut self, f: impl FnOnce(&mut Self)) {
        let len = self.shadowed.len();
        f(self);
        for n in self.shadowed.drain(len..) {
            if let Some(c) = self.shadow.get_mut(&n) {
                *c -= 1;
            }
        }
    }

    fn block(&mut self, exprs: &[Expr]) {
        self.scoped(|w| {
            for e in exprs {
                match &e.kind {
                    // CR claude for claude: [bug/critical] A `use` in a function's body
                    // marks the name it binds as local and drops the path it imports,
                    // so `open_outer_capture` never sees that the function captures an
                    // outer binding. `let f = |x| { use self::acc as b; (b.a, x) }` is
                    // then generalized over an `acc` whose type is still open, and a
                    // later write of another type to `acc` reaches values the check
                    // typed from the first. The check accepts the program, and the
                    // kernel reads an i64 as a string's pointer: the process aborts
                    // dereferencing an address the program picked. Two more forms
                    // escape because `open_outer_capture` looks the body's names up in
                    // the scope around the lambda, where they do not resolve: a glob
                    // (`use super::*; cur.sel`) and an imported module (`use
                    // package::st; st::cur.sel`). So recording each item's path here is
                    // not enough. Resolve every reference of the body through the
                    // `use`s in force where it stands (named, renamed, module and glob,
                    // each holding through its whole block), then judge the binding it
                    // reaches. Pin all four forms, a read above the `use`, and a `use`
                    // in a `fresh` body. The `Use` case of the `SeqMachine` arm below
                    // is dead: a seq refuses a `use` outside a lambda. Probe:
                    // design/review-2026-12-26/repro/c-bind-use-in-body-capture.gx.
                    // (c-bind-01)
                    ExprKind::Use { names, .. } => {
                        for item in names.iter() {
                            if let Some(local) = item.bound_name() {
                                w.nearer(local.into());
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

    fn note_ref(&mut self, name: &ModPath) {
        let parts: SmallVec<[&str; 4]> = Path::parts(&**name).collect();
        if let [n] = &parts[..]
            && self.shadow.get(*n).is_some_and(|c| *c > 0)
        {
            return;
        }
        self.refs.push(name.clone());
    }

    fn expr(&mut self, e: &Expr) {
        crate::stack::ensure_sufficient(|| match &e.kind {
            ExprKind::Ref { name } => self.note_ref(name),
            ExprKind::Connect { name, value, .. } => {
                self.note_ref(name);
                self.expr(value)
            }
            ExprKind::Bind(b) if b.kind.is_rec() => self.scoped(|w| {
                w.bound(&b.pattern);
                w.expr(&b.value)
            }),
            ExprKind::Lambda(l) => self.scoped(|w| {
                for arg in l.args.iter() {
                    if let Some(d) = arg.kind.default() {
                        w.expr(d)
                    }
                }
                l.args.iter().for_each(|a| w.bound(&a.pattern));
                if let expr::LambdaBody::Expr(body) = &l.body {
                    w.expr(body)
                }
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
                for _ in 0..nscopes {
                    m_bounds.push(LPooled::take());
                }
                let mut active: SmallVec<[usize; 8]> = SmallVec::from_iter([0usize]);
                let mut cur_scope = 0usize;
                let saved_shadowed = self.shadowed.len();
                let enter_scope =
                    |w: &mut Self, s: usize, m_bounds: &[LPooled<Vec<CompactString>>]| {
                        for n in m_bounds[s].iter() {
                            *w.shadow.entry(n.clone()).or_insert(0) += 1;
                        }
                    };
                let exit_scope =
                    |w: &mut Self, s: usize, m_bounds: &[LPooled<Vec<CompactString>>]| {
                        for n in m_bounds[s].iter() {
                            if let Some(c) = w.shadow.get_mut(n) {
                                *c -= 1;
                            }
                        }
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
                            exit_scope(self, popped, &m_bounds);
                        }
                        for &pushed in &path[common..] {
                            enter_scope(self, pushed, &m_bounds);
                            active.push(pushed);
                        }
                        cur_scope = target;
                    }
                    for e in step.items.iter() {
                        match &e.kind {
                            ExprKind::Use { names, .. } => {
                                for item in names.iter() {
                                    if let Some(local) = item.bound_name() {
                                        let local: CompactString = local.into();
                                        *self.shadow.entry(local.clone()).or_insert(0) +=
                                            1;
                                        m_bounds[cur_scope].push(local);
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
                    exit_scope(self, popped, &m_bounds);
                }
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

#[cfg(test)]
#[path = "writes_test.rs"]
mod test;
