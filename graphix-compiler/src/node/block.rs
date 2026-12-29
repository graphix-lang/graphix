use super::{
    RUNTIME_BIND, TypeDef, bind,
    compiler::{self, compile_module},
    error, lambda, module, prune, traits,
};
use crate::{
    BindId, CFlag, CompileCtx, ExecCtx, Node, NodeView, ParMode, Scope, TagValue, Update,
    bailat,
    branch::{Live, as_part, fork_point, on_pool, timed},
    cost::{ForkSite, Meter},
    defer_unresolved_names, env,
    explain::{Because, Explain},
    expr::{
        At, ErrorContext, ErrorSite, Expr, ExprId, ExprKind, ModPath, ModuleKind,
        ParserContext, Source,
    },
    fusion::{
        self,
        emit::{BodyCx, CompiledExpr, emit_block_node},
        fuse,
    },
    image::{
        self, ImageBuf,
        nodes::{NodeTag, decode_nodes, encode_nodes, put_tag},
    },
    typ::{
        Type, TypeRef, bounds,
        tvar::{AtStatement, TaskContext},
    },
    wrap,
};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::CompactString;
use enumflags2::BitFlags;
use netidx_core::{
    pack::{Pack, PackError},
    path::Path,
};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    iter, mem,
    sync::{
        OnceLock,
        atomic::{AtomicBool, Ordering},
    },
};
use triomphe::{Arc, ThinArc};

#[derive(Debug)]
pub struct Block {
    pub(crate) module: bool,
    /// A file module's path, which its delete unbinds from the lexical
    /// maps.
    declared: Option<ModPath>,
    /// A module's: a `let` among its children re-raised at a wake in the
    /// last update that walked it, and the block around it has not taken
    /// that back yet.
    reraised: bool,
    /// A module's: the lets of the block around it, which it marks when it
    /// notes a re-raise.
    around: Option<Lets>,
    pub(crate) spec: image::LazySpec,
    pub(crate) children: Box<[Node]>,
    /// Indices of `catch(e) expr` children, in syntactic order.
    /// update/typecheck run the covered children first, then catches in
    /// reverse syntactic order: an inner handler's rethrow delivers to
    /// its predecessor, which only sees it if it updates after.
    pub(crate) catches: Box<[usize]>,
    /// The children that are `let`s or modules, whose wake re-raises a
    /// non-module block takes back at its end and a module notes for the
    /// block around it (`Bind::take_back_reraised`).
    lets: Option<Lets>,
    /// The block's production when it cannot hand back its last
    /// child's borrow: after a catch pass or a forked run.
    resident: TagValue,
    pub(crate) runs: Runs,
}

/// A statement list's runs for forking: as the analysis planned them
/// (`analysis::plan_forks`), which an image carries, and their fork
/// points, made at the first update that may fork (planned there for a
/// body no analysis reached).
#[derive(Debug, Default)]
pub(crate) struct Runs {
    pub(crate) planned: OnceLock<Box<[(u32, u32)]>>,
    sites: Option<Box<[(u32, u32, ForkSite)]>>,
}

/// Decode ascending catch indices bounded by `len`.
pub(crate) fn decode_catches(
    buf: &mut &[u8],
    len: usize,
) -> Result<Box<[usize]>, PackError> {
    let n = image::decode_count(buf, 1)?;
    let mut catches = Vec::with_capacity(n.min(image::PREALLOC_CAP));
    let mut prev: Option<usize> = None;
    for _ in 0..n {
        let c = usize::decode(buf)?;
        if c >= len || prev.is_some_and(|p| c <= p) {
            return Err(PackError::InvalidFormat);
        }
        prev = Some(c);
        catches.push(c);
    }
    Ok(catches.into_boxed_slice())
}

impl Runs {
    pub(crate) fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.planned.get().map(|p| p.to_vec()).encode(buf)
    }

    pub(crate) fn image_decode(buf: &mut &[u8], len: usize) -> Result<Self, PackError> {
        let runs = Self::default();
        if bool::decode(buf)? {
            let n = image::decode_count(buf, 2)?;
            let mut p = Vec::with_capacity(n.min(image::PREALLOC_CAP));
            for _ in 0..n {
                let a = u32::decode(buf)?;
                let b = u32::decode(buf)?;
                if a > b || (b as usize) > len {
                    return Err(PackError::InvalidFormat);
                }
                p.push((a, b));
            }
            let _ = runs.planned.set(p.into_boxed_slice());
        }
        Ok(runs)
    }

    /// Whether a block of `len` statements updates run by run.
    fn forks(ctx: &ExecCtx<'_>, len: usize) -> bool {
        len > 1 && ctx.fork_mode() != ParMode::Off
    }

    /// Update a block's `children`: run by run, each forked where its
    /// site says, when the runtime forks, else in order; the catches last,
    /// in reverse syntactic order. The last child's production (a block
    /// never ends in a catch); `None` when there are no children.
    pub(crate) fn update(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        children: &mut [Node],
        catches: &[usize],
        module: bool,
    ) -> Option<TagValue> {
        let last = children.len();
        if !Self::forks(ctx, last) {
            let mut res = None;
            for i in evaluation_order(last, catches) {
                if ctx.control.interrupted() {
                    return None;
                }
                let tv = children[i].update(ctx);
                if i + 1 == last {
                    res = Some(tv.clone());
                }
            }
            return res;
        }
        let Self { planned, sites } = self;
        let sites = sites.get_or_insert_with(|| {
            planned
                .get_or_init(|| {
                    crate::analysis::plan_block(children, catches, module, ctx)
                })
                .iter()
                .map(|&(a, b)| (a, b, ForkSite::planned()))
                .collect()
        });
        let mut res: Option<TagValue> = None;
        for (a, b, site) in sites.iter_mut() {
            if ctx.control.interrupted() {
                return None;
            }
            let (a, b) = (*a, *b);
            let tv = update_run(ctx, &mut children[a as usize..b as usize], site);
            if b as usize == last {
                res = Some(tv.clone());
            }
        }
        for &c in catches.iter().rev() {
            if ctx.control.interrupted() {
                return None;
            }
            children[c].update(ctx);
        }
        res
    }
}

/// Whether the `let` or module `n` holds what a wake re-raised and its
/// block has not taken back: a module notes it as its update ends.
pub(crate) fn holds_reraised(n: &Node) -> bool {
    match n.view() {
        NodeView::Bind(b) => b.holds_reraised(),
        NodeView::Block(b) => b.reraised,
        NodeView::Module(m) => m.reraised(),
        _ => false,
    }
}

/// Take back what a wake re-raised to the `let` `n`, or to the `let`s of
/// the module `n`, whose names the block around it reads.
pub(crate) fn take_back_reraised(n: &mut Node, ctx: &mut ExecCtx<'_>) {
    if !holds_reraised(n) {
        return;
    }
    if let Some(b) = n.downcast_mut::<bind::Bind>() {
        return b.take_back_reraised(ctx);
    }
    crate::stack::ensure_sufficient(|| {
        if let Some(b) = n.downcast_mut::<Block>() {
            b.take_back_reraised(ctx)
        } else if let Some(m) = n.downcast_mut::<module::Module>() {
            m.take_back_reraised(ctx)
        }
    })
}

/// The `let` and module children of a block or a module, by index, and
/// the mark one of them sets when a wake re-raised to it, which the block
/// reads and clears as its update ends: only an update after a re-raise
/// visits them.
#[derive(Debug, Clone)]
pub(crate) struct Lets(ThinArc<AtomicBool, u32>);

impl Lets {
    /// The `let`s and modules among `children`, each handed these to
    /// mark; `None` when there are none. A module's names are the block
    /// around it to read, so that block takes back what its `let`s
    /// re-raise.
    pub(crate) fn wire(children: &mut [Node]) -> Option<Self> {
        let mut at: SmallVec<[u32; 8]> = SmallVec::new();
        for (i, n) in children.iter().enumerate() {
            match n.view() {
                NodeView::Bind(_) | NodeView::Module(_) => at.push(i as u32),
                NodeView::Block(b) if b.module => at.push(i as u32),
                _ => (),
            }
        }
        if at.is_empty() {
            return None;
        }
        let lets = Self(ThinArc::from_header_and_iter(
            AtomicBool::new(false),
            at.iter().copied(),
        ));
        for i in lets.iter() {
            let n = &mut children[i];
            let around = Some(lets.clone());
            if let Some(b) = n.downcast_mut::<bind::Bind>() {
                b.around = around
            } else if let Some(b) = n.downcast_mut::<Block>() {
                b.around = around
            } else if let Some(m) = n.downcast_mut::<module::Module>() {
                m.around = around
            }
        }
        Some(lets)
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = usize> + '_ {
        self.0.slice.iter().map(|i| *i as usize)
    }

    /// One of the lets holds a re-raise this update.
    pub(crate) fn mark(&self) {
        self.0.header.header.store(true, Ordering::Relaxed)
    }

    /// Whether one of the lets marked since the last take.
    pub(crate) fn take_mark(lets: &Option<Self>) -> bool {
        lets.as_ref().is_some_and(|l| l.0.header.header.swap(false, Ordering::Relaxed))
    }
}

impl Block {
    /// Take back what a wake re-raised to the `let`s among the children,
    /// those of the modules among them included.
    fn take_back_reraised(&mut self, ctx: &mut ExecCtx<'_>) {
        self.reraised = false;
        let Self { lets: Some(lets), children, .. } = self else { return };
        for i in lets.iter() {
            take_back_reraised(&mut children[i], ctx)
        }
    }

    /// Build a `Block` from compiled children. A module produces no
    /// value; a non-module block's value is its last child's.
    pub fn new(module: bool, children: Box<[Node]>, spec: Arc<Expr>) -> Node {
        Self::with(module, None, spec, children, Box::default(), Runs::default())
    }

    pub(super) fn with(
        module: bool,
        declared: Option<ModPath>,
        spec: impl Into<image::LazySpec>,
        mut children: Box<[Node]>,
        catches: Box<[usize]>,
        runs: Runs,
    ) -> Node {
        Node::new(Self {
            module,
            declared,
            reraised: false,
            around: None,
            spec: spec.into(),
            lets: Lets::wire(&mut children),
            children,
            catches,
            resident: TagValue::phantom(),
            runs,
        })
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        module: bool,
        declared: Option<ModPath>,
        exprs: &Arc<[Expr]>,
    ) -> Result<Node> {
        let (children, catches) =
            compile_block_children(ctx, flags, scope, top_id, module, exprs.iter())?;
        Ok(Self::with(module, declared, spec, children, catches, Runs::default()))
    }
}

/// Compile a statement list: each `catch(e) expr` child compiles
/// through [`error::Catch::compile`], which advances the dynamic scope
/// for all subsequent siblings. Returns the children in syntactic order
/// plus the catch indices.
pub(crate) fn compile_block_children<'a>(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    top_id: ExprId,
    module: bool,
    exprs: impl Iterator<Item = &'a Expr>,
) -> Result<(Box<[Node]>, Box<[usize]>)> {
    let exprs: SmallVec<[&'a Expr; 32]> = exprs.collect();
    // pre-register the block's `mod` names so resolution is independent
    // of declaration order; the `Module` arm is told, so its own
    // duplicate guard does not trip
    let mut dup = None;
    for e in exprs.iter() {
        module::declared_modules(e, &mut |name| {
            let p = ModPath(scope.lexical.append(name));
            if ctx.env.lexical.modules.contains(&p) {
                dup.get_or_insert_with(|| {
                    anyhow!("duplicate module definition {p}").at(&(*e))
                });
            }
            ctx.env.lexical.modules.insert_cow(p);
        });
    }
    if let Some(e) = dup {
        return Err(e);
    }
    let n = exprs.len();
    let typedefs: SmallVec<[ArcStr; 4]> = exprs
        .iter()
        .enumerate()
        .filter_map(|(i, e)| match &e.kind {
            ExprKind::TypeDef(td) if module || i + 1 < n => Some(td.name.name.clone()),
            _ => None,
        })
        .collect();
    let declares_types = !typedefs.is_empty();
    if declares_types {
        ctx.block_typedefs.push((scope.lexical.clone(), typedefs));
    }
    let list = &scope.lexical;
    ctx.env.open_block(
        list,
        exprs.iter().filter_map(|e| match &e.kind {
            ExprKind::TypeDef(td) => Some(td.name.name.as_str()),
            _ => None,
        }),
    );
    let pending = ctx.pending_imports.len();
    let installed = module::install_uses(ctx, flags, scope, module, &exprs);
    let (mut waiting_uses, reopened) = match installed {
        Ok(installed) => installed,
        Err(e) => {
            if declares_types {
                ctx.block_typedefs.pop();
            }
            ctx.env.close_block(list);
            return Err(e);
        }
    };
    let brings = waiting_uses.brings();
    let mut scope = scope.clone();
    let mut children: LPooled<Vec<Node>> = LPooled::take();
    let mut catches: LPooled<Vec<usize>> = LPooled::take();
    let statement =
        |ctx: &mut CompileCtx,
         scope: &Scope,
         i: usize,
         e: &Expr,
         use_installed: bool,
         on_trait_declared: &mut dyn FnMut(&mut CompileCtx) -> Result<()>| {
            let at = StmtAt::Block {
                value: !module && i + 1 == n,
                last: i + 1 == n,
                use_installed,
            };
            let boundary = prune::Prune::boundary(ctx);
            let (node, next) = ctx.in_boundary(Some(&boundary), |ctx| {
                compile_statement_with(
                    ctx,
                    flags,
                    e,
                    scope,
                    top_id,
                    at,
                    on_trait_declared,
                )
            })?;
            Ok::<_, anyhow::Error>((prune::Prune::wrap(boundary, node), next))
        };
    // a list's types are in force throughout it: each is declared before
    // any other statement compiles, and stands where it is written. One
    // that applies an alias the list defines below it waits for the alias;
    // one whose alias a module of the list defines is left to its statement
    let declares = |(i, e): &(usize, &Expr)| {
        matches!(e.kind, ExprKind::TypeDef(_)) && (module || i + 1 < n)
    };
    let mut types: SmallVec<[(usize, Node); 4]> = SmallVec::new();
    let mut waiting: SmallVec<[(usize, &Expr); 4]> =
        exprs.iter().copied().enumerate().filter(declares).collect();
    let declared = (|| -> Result<()> {
        loop {
            let before = waiting.len();
            let mut k = 0;
            while k < waiting.len() {
                let (i, e) = waiting[k];
                match statement(ctx, &scope, i, e, false, &mut |_| Ok(())) {
                    Ok((node, _)) => {
                        types.push((i, node));
                        waiting.remove(k);
                    }
                    Err(e)
                        if e.downcast_ref::<env::AppliedLate>().is_some()
                            || e.downcast_ref::<env::ChangesLater>().is_some() =>
                    {
                        k += 1
                    }
                    Err(e) => return Err(e),
                }
            }
            if waiting.is_empty() || waiting.len() == before {
                return Ok(());
            }
        }
    })();
    types.sort_unstable_by_key(|(i, _)| *i);
    let mut types = types.into_iter().peekable();
    // a method's name is its own body's alone, in another's a bare name is
    // the trait's dispatcher: a method block binds its names at its end
    let mut methods = Path::basename(&**list)
        .is_some_and(crate::is_method_block)
        .then(env::Map::<CompactString, BindId>::new);
    let compiled = declared.and_then(|()| {
        exprs.iter().copied().enumerate().try_for_each(|(i, e)| {
            if matches!(e.kind, ExprKind::Catch(_)) {
                catches.push(i);
            }
            let declares_mod = module::declares_module(e);
            if brings && declares_mod {
                ctx.env.settle_statement(list, i)
            }
            match types.next_if(|(at, _)| *at == i) {
                Some((_, node)) => children.push(node),
                None => {
                    let use_installed = matches!(e.kind, ExprKind::Use { .. })
                        && !waiting_uses.is_waiting(i);
                    let mut on_trait_declared = |ctx: &mut CompileCtx| {
                        if brings {
                            ctx.env.settle_statement(list, i);
                        }
                        waiting_uses.retry(ctx, flags, &scope, i + 1)
                    };
                    let (node, next) = statement(
                        ctx,
                        &scope,
                        i,
                        e,
                        use_installed,
                        &mut on_trait_declared,
                    )?;
                    scope = next;
                    children.push(node);
                    if let Some(methods) = &mut methods
                        && let Some(bound) = ctx.env.lexical.binds.remove_cow(list)
                    {
                        for (name, id) in &bound {
                            methods.insert_cow(name.clone(), *id);
                        }
                    }
                    if declares_mod {
                        waiting_uses.retry(ctx, flags, &scope, i + 1)?;
                    }
                }
            }
            Ok::<_, anyhow::Error>(())
        })
    });
    if declares_types {
        ctx.block_typedefs.pop();
    }
    let compiled = compiled.and_then(|()| {
        waiting_uses
            .declared()
            .try_for_each(|(n, module)| ctx.env.check_import_beside(list, n, module))
    });
    if compiled.is_ok() {
        module::settle_list_imports(ctx, pending)
    }
    ctx.env.close_block(list);
    ctx.env.close_list(list, reopened);
    if let Some(methods) = methods
        && methods.len() > 0
    {
        ctx.env.lexical.binds.insert_cow(list.clone(), methods);
    }
    compiled?;
    for n in children.iter() {
        defer_typedef_names(ctx, n)?;
    }
    Ok((Box::from_iter(children.drain(..)), Box::from_iter(catches.drain(..))))
}

/// Whether the name `tr` writes means, by the end of the compile, a type
/// a later statement of a block being compiled declares: the block declares
/// it and has not yet, and no scope between declares it either. What the
/// name means now is not what it will mean.
pub(crate) fn later_typedef(ctx: &CompileCtx, tr: &TypeRef) -> bool {
    let (1, Some(name)) = (Path::levels(&*tr.name), Path::basename(&*tr.name)) else {
        return false;
    };
    let key = CompactString::from(name);
    let declared = |scope: &str| {
        let scope = ModPath(Path::from(ArcStr::from(scope)));
        ctx.env.lexical.typedefs.get(&scope).is_some_and(|m| m.get(&key).is_some())
    };
    ctx.block_typedefs.iter().any(|(block, names)| {
        names.iter().any(|n| n.as_str() == name)
            && Path::is_parent(&**block, &*tr.scope)
            && !Path::dirnames(&*tr.scope)
                .rev()
                .filter(|s| Path::is_parent(&**block, s))
                .any(declared)
    })
}

/// Defer the names a type definition's body writes (`defer_unresolved_names`),
/// once every name its statement list declares is registered.
pub(crate) fn defer_typedef_names(ctx: &mut CompileCtx, n: &Node) -> Result<()> {
    let NodeView::TypeDef(td) = n.view() else { return Ok(()) };
    let Some(def) = ctx
        .env
        .lexical
        .typedefs
        .get(&td.scope)
        .and_then(|m| m.get(&CompactString::from(td.name.as_str())))
    else {
        return Ok(());
    };
    let bodies: LPooled<Vec<Type>> =
        iter::once(def.typ().clone()).chain(def.rep.clone()).collect();
    let bounds: LPooled<Vec<Type>> =
        def.params().iter().filter_map(|(_, c)| c.clone()).collect();
    for t in bodies.iter() {
        let before = ctx.pending_names.len();
        if defer_unresolved_names(ctx, t, &td.spec)? {
            t.rewrite_trait_args(&ctx.env).at(&td.spec)?;
        }
        if ctx.pending_names.len() > before {
            ctx.pending_names.push(crate::Pending::Body(t.clone(), (*td.spec).clone()));
        }
    }
    // CR claude for claude: [bug/medium] A parameter's bound is not asked again whether
    // it uses a trait as a type, as the bodies above are. `type T<'f: Array<S>> =
    // Array<'f>` over a trait S of the same statement list passes the check, because S
    // was not yet a trait when `Env::deftype` called `check_bound`. The build then
    // fails with "undefined type S" or "no implementation of S for S"; the same bound
    // over `Eq` is refused by the check. `defer_written_names` has the same gap for a
    // lambda header or a trait method's declaration that stands above the trait, since
    // `trait_as_type` does not look inside a variable's bounds. Call `check_bound` on
    // each bound here that names a trait, and on the signature's own bounds there, and
    // ask again at the end of the check for a bound that still holds an unresolved
    // name. That must be `check_bound`, not `Pending::Body`'s `rewrite_trait_args`,
    // which refuses a bare trait: `type T<'f: S>` in a block above `trait S` is legal
    // today and must stay so. probe:
    // design/review-2026-12-26/repro/t-fntyp-trait-in-typedef-bound.gx and
    // design/review-2026-12-26/repro/t-fntyp-trait-in-quantifier-bound.gx (t-fntyp-01)
    for t in bounds.iter() {
        defer_unresolved_names(ctx, t, &td.spec)?;
    }
    Ok(())
}

/// Where a statement stands: a top-level statement, or one of a block's,
/// `value` when it is the block's value (not a module block's).
#[derive(Clone, Copy)]
pub(crate) enum StmtAt {
    TopLevel,
    /// `value`: the statement is the block's value, its last statement
    /// unless the block is a module's body.
    /// `use_installed`: a `use` already installed by [`module::install_uses`]
    /// or [`module::WaitingUses::retry`].
    Block {
        value: bool,
        last: bool,
        use_installed: bool,
    },
}

/// Compile one statement of a block or a top level: a declaration
/// (`let`, `catch`, `use`, `mod`, `type`, `trait`, `impl`) or an
/// expression. Returns the scope the statements after it compile in,
/// which a `catch` covers. In a block's value slot a declaration other
/// than a `let` compiles as an expression, which refuses it; a dynamic
/// module is an expression.
pub(crate) fn compile_statement(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    e: &Expr,
    scope: &Scope,
    top_id: ExprId,
    at: StmtAt,
) -> Result<(Node, Scope)> {
    compile_statement_with(ctx, flags, e, scope, top_id, at, &mut |_| Ok(()))
}

fn compile_statement_with(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    e: &Expr,
    scope: &Scope,
    top_id: ExprId,
    at: StmtAt,
    on_trait_declared: &mut dyn FnMut(&mut CompileCtx) -> Result<()>,
) -> Result<(Node, Scope)> {
    let predeclared = matches!(at, StmtAt::Block { .. });
    // an attribute decorates a computation; a declaration has none
    let declaration = match &e.kind {
        ExprKind::Catch(_)
        | ExprKind::Use { .. }
        | ExprKind::TypeDef(_)
        | ExprKind::Trait(_)
        | ExprKind::Impl(_) => true,
        ExprKind::Module { value, .. } => !matches!(&**value, ModuleKind::Dynamic { .. }),
        _ => false,
    };
    // a `#` name is a lowering's, which no source can spell
    if declaration
        && let Some(attr) =
            e.dec.as_ref().and_then(|d| d.attrs.iter().find(|a| !a.name.starts_with('#')))
    {
        bailat!(
            e,
            "#[{}] on a declaration: an attribute decorates a computation",
            attr.name
        )
    }
    let node = match &e.kind {
        ExprKind::Catch(_) if matches!(at, StmtAt::Block { last: true, .. }) => {
            bailat!(
                e,
                "a catch covers the statements after it, and the last statement of a \
                 block has none: it would cover nothing"
            )
        }
        ExprKind::Catch(c) => {
            let spec = ctx.shared_spec(e.clone());
            return error::Catch::compile(ctx, flags, spec, scope, top_id, c);
        }
        // CR claude for claude: [bug/low] A dynamic module in statement position is
        // compiled here by `compile_module`, so it never reaches `compile_inner`, where
        // attributes are read. `#[bogus] mod d dynamic { .. }` is accepted without a
        // word, and #[parallel], #[sync], #[async], #[pure] and #[tail_recursive] there
        // assert nothing; the build refuses each in the form `let s = #[bogus] mod d
        // dynamic { .. }`. Have this arm call `compiler::compile_sink`, whose Module
        // arm in `compile_kind` already compiles a dynamic module and finds
        // `predeclared` itself. Keep the arm: without it the general `ExprKind::Module`
        // arm below takes the statement and calls `compile_module` just the same.
        // probe: design/review-2026-12-26/repro/c-node-mod-dynamic-mod-attr-ignored.gx
        // (c-node-mod-03)
        ExprKind::Module { name, value }
            if matches!(&**value, ModuleKind::Dynamic { .. }) =>
        {
            let spec = ctx.shared_spec(e.clone());
            compile_module(ctx, flags, spec, scope, top_id, name, value, predeclared)
        }
        ExprKind::Bind(_) => {
            compiler::compile_statement_expr(ctx, flags, e.clone(), scope, top_id)
        }
        _ if matches!(at, StmtAt::Block { value: true, .. }) => {
            compiler::compile_sink(ctx, flags, e.clone(), scope, top_id)
        }
        ExprKind::Use { .. }
            if matches!(at, StmtAt::Block { use_installed: true, .. }) =>
        {
            Ok(super::Nop::new(Type::Bottom))
        }
        ExprKind::Use { reexport, names } => {
            let spec = ctx.shared_spec(e.clone());
            module::compile_use(ctx, flags, spec, scope, *reexport, names)
        }
        ExprKind::Module { name, value } => {
            let spec = ctx.shared_spec(e.clone());
            compile_module(ctx, flags, spec, scope, top_id, name, value, predeclared)
        }
        ExprKind::TypeDef(td) => {
            let spec = ctx.shared_spec(e.clone());
            TypeDef::compile(ctx, spec, scope, &td.name, &td.params, &td.body)
        }
        ExprKind::Trait(t) => {
            let spec = ctx.shared_spec(e.clone());
            let def = if matches!(at, StmtAt::TopLevel) {
                let mut later = env::Unsettled::default();
                later.traits.push((0, t.name.as_str().into()));
                let reopened = ctx.env.open_list(&scope.lexical, later);
                let res = traits::Trait::declare(ctx, &spec, scope, t);
                ctx.env.close_list(&scope.lexical, reopened);
                res?
            } else {
                let def = traits::Trait::declare(ctx, &spec, scope, t)?;
                on_trait_declared(ctx)?;
                def
            };
            traits::Trait::compile_defaults(ctx, flags, spec, scope, t, def, top_id)
        }
        ExprKind::Impl(im) => {
            let spec = ctx.shared_spec(e.clone());
            traits::Impl::compile(ctx, flags, spec, scope, im, top_id)
        }
        _ => compiler::compile_sink(ctx, flags, e.clone(), scope, top_id),
    }?;
    Ok((node, scope.clone()))
}

/// Update a run of independent statements in order, or forked where
/// its site's plan says: the last statement's production.
fn update_run<'a>(
    ctx: &mut ExecCtx<'_>,
    nodes: &'a mut [Node],
    site: &mut ForkSite,
) -> &'a TagValue {
    fork_point(ctx, nodes, site, update_in_order, |_, last| last)
}

fn update_in_order<'a>(
    ctx: &mut ExecCtx<'_>,
    nodes: &'a mut [Node],
    mut meter: Option<&mut Meter<'_>>,
) -> &'a TagValue {
    nodes
        .iter_mut()
        .enumerate()
        .fold(TagValue::phantom_ref(), |_, (i, n)| timed(&mut meter, i, || n.update(ctx)))
}

/// A block's children in evaluation order: those a `catch` covers in
/// order, then the catches innermost first, so a handler sees every error
/// its covered statements raise. `catches` is ascending.
pub(crate) fn evaluation_order(
    len: usize,
    catches: &[usize],
) -> impl Iterator<Item = usize> + '_ {
    let mut next = catches.iter().copied().peekable();
    (0..len)
        .filter(move |i| next.next_if_eq(i).is_none())
        .chain(catches.iter().rev().copied())
}

/// A statement's check result: its errors carry the statement, and in a
/// module's body the module's origin.
fn statement_result(r: Result<()>, n: &Node, module: bool) -> Result<()> {
    let r = wrap!(n, r);
    match module {
        true => r.map_err(|e| {
            let ori = &n.spec().ori;
            let frame_ori = e
                .downcast_ref::<ErrorContext>()
                .map(|c| &c.expr().ori)
                .or_else(|| e.downcast_ref::<ErrorSite>().map(|s| &s.expr().ori))
                .or_else(|| e.downcast_ref::<ParserContext>().map(|p| &p.ori));
            let same_origin = frame_ori.is_some_and(|o| {
                o.source == ori.source
                    && (!matches!(ori.source, Source::Unspecified) || o.text == ori.text)
            });
            if same_origin { e } else { e.context(ori.clone()) }
        }),
        false => r,
    }
}

/// Run `check` over each statement of `work` in its compile task, in
/// parallel, and join the tasks in order: the first error in order is
/// the body's.
fn check_in_tasks(
    ctx: &mut CompileCtx,
    mut work: LPooled<Vec<(&mut Node, CompileCtx)>>,
    module: bool,
    check: impl Fn(&mut Node, &mut CompileCtx) -> Result<()> + Sync,
) -> Result<()> {
    let cx = TaskContext::current();
    let by_bounds = bounds::checking();
    let control = ctx.control.clone();
    let control = &*control;
    let tokio = tokio::runtime::Handle::try_current().ok();
    let live = Live::start(control, work.len());
    let mut results: LPooled<Vec<(Result<()>, Option<bounds::Tasked>)>> = LPooled::take();
    let check_task = |(n, task): &mut (&mut Node, CompileCtx)| {
        as_part(control, tokio.as_ref(), &live, || {
            let _cx = cx.clone().enter();
            let (r, solved) =
                bounds::in_task(by_bounds, || task.run_task(|task| check(n, task)));
            (statement_result(r, n, module), solved)
        })
    };
    match control.eval_pool().filter(|p| p.current_num_threads() > 1) {
        Some(_) => {
            control.compile_forked();
            on_pool(control, |pool| pool.map(&mut work, &mut results, check_task))
        }
        None => results.extend(work.iter_mut().map(check_task)),
    }
    for ((_, task), (_, solved)) in work.drain(..).zip(results.iter_mut()) {
        ctx.join(task);
        if let Some(solved) = solved.take() {
            bounds::absorb(solved)
        }
    }
    results.drain(..).map(|(r, _)| r).find(|r| r.is_err()).unwrap_or(Ok(()))
}

/// Run a typecheck `pass` over `nodes` in [`evaluation_order`]. A module
/// body's errors also carry each statement's origin, the file it is in.
pub(crate) fn typecheck_in_order(
    ctx: &mut CompileCtx,
    nodes: &mut [Node],
    catches: &[usize],
    module: bool,
    mut pass: impl FnMut(&mut Node, &mut CompileCtx) -> Result<()>,
) -> Result<()> {
    for i in evaluation_order(nodes.len(), catches) {
        let n = &mut nodes[i];
        let r = pass(n, ctx);
        statement_result(r, n, module)?
    }
    Ok(())
}

/// Check a block's statements (`typecheck0`) in [`evaluation_order`]. A
/// run of static modules checks in compile tasks, after the statements
/// before it: a body reaches its siblings only through their
/// interfaces (an impl a sibling's body adds undeclared is hidden from
/// it, `Env::hidden_impls`), so no module's check reads another's. The
/// tasks join in order; the first error in order is the block's.
pub(crate) fn typecheck0_statements(
    ctx: &mut CompileCtx,
    nodes: &mut [Node],
    catches: &[usize],
    module: bool,
) -> Result<()> {
    for n in catches.iter().map(|i| &nodes[*i]) {
        if let NodeView::Catch(c) = n.view() {
            statement_result(c.hold_written(ctx), n, module)?
        }
    }
    let order: LPooled<Vec<usize>> = evaluation_order(nodes.len(), catches).collect();
    let mut slots: LPooled<Vec<Option<&mut Node>>> = nodes.iter_mut().map(Some).collect();
    let is_static_module = |n: &Option<&mut Node>| {
        n.as_deref().is_some_and(|n| match n.view() {
            NodeView::Module(m) => m.is_static(),
            _ => false,
        })
    };
    // a module's check sees no static sibling's undeclared impl, whether
    // it checks in a run or alone
    let siblings: LPooled<Vec<ModPath>> = slots
        .iter()
        .filter(|n| is_static_module(n))
        .filter_map(|n| module_path(n.as_deref()?))
        .collect();
    let mut at = 0;
    while at < order.len() {
        let run =
            order[at..].iter().take_while(|i| is_static_module(&slots[**i])).count();
        if run >= 2 && !RUNTIME_BIND.get() {
            let run_nodes = order[at..at + run]
                .iter()
                .map(|i| slots[*i].take().expect("an order visits each once"));
            typecheck0_modules(ctx, run_nodes, &siblings, module)?;
            at += run;
        } else {
            let n = slots[order[at]].take().expect("an order visits each once");
            let prev = ctx.env.hidden_impls.clone();
            if let NodeView::Module(m) = n.view()
                && m.is_static()
            {
                let own = m.scope.lexical.clone();
                ctx.env.hidden_impls = Arc::new(hide_siblings(&prev, &siblings, &own));
            }
            let r = {
                let _at = AtStatement::enter(order[at]);
                n.typecheck0(ctx)
            };
            ctx.env.hidden_impls = prev;
            statement_result(r, n, module)?;
            at += 1;
        }
    }
    Ok(())
}

/// The scope of a module statement.
fn module_path(n: &Node) -> Option<ModPath> {
    match n.view() {
        NodeView::Module(m) => Some(m.scope.lexical.clone()),
        _ => None,
    }
}

/// `hidden` and every sibling but `own`.
fn hide_siblings(
    hidden: &[ModPath],
    siblings: &[ModPath],
    own: &ModPath,
) -> Vec<ModPath> {
    hidden.iter().chain(siblings.iter().filter(|p| *p != own)).cloned().collect()
}

/// Check each module of a run in a compile task forked before any runs.
fn typecheck0_modules<'a>(
    ctx: &mut CompileCtx,
    run: impl Iterator<Item = &'a mut Node>,
    siblings: &[ModPath],
    module: bool,
) -> Result<()> {
    let mut run: LPooled<Vec<&mut Node>> = run.collect();
    let mut work: LPooled<Vec<(&mut Node, CompileCtx)>> =
        run.iter_mut().map(|n| (&mut **n, ctx.fork())).collect();
    for (n, task) in work.iter_mut() {
        let own = module_path(n).expect("a run is of modules");
        task.env.hidden_impls =
            Arc::new(hide_siblings(&task.env.hidden_impls, siblings, &own));
    }
    check_in_tasks(ctx, work, module, |n, task| n.typecheck0(task))?;
    // an interface binding takes a sibling's definition only once the
    // run's tasks joined: each task was forked before the others checked.
    // Loop to fixpoint so chained re-exports across siblings settle in any order.
    loop {
        let mut changed = false;
        for n in run.iter() {
            if let NodeView::Module(m) = n.view() {
                changed |= m.proxy_lambda_defs(ctx);
            }
        }
        if !changed {
            break;
        }
    }
    Ok(())
}

/// A statement's `typecheck1`.
fn typecheck1_statement(n: &mut Node, ctx: &mut CompileCtx) -> Result<()> {
    n.typecheck1(ctx)
}

/// Whether `node` can trigger static instantiation during `typecheck1`
/// (outside nested lambda bodies).
fn may_bind_static(node: &Node) -> bool {
    crate::stack::ensure_sufficient(|| match node.view() {
        NodeView::CallSite(_)
        | NodeView::Module(_)
        | NodeView::MapQ(_)
        | NodeView::FoldQ(_)
        | NodeView::SeqMachine(_)
        | NodeView::Impl(_) => true,
        NodeView::Lambda(_) => false,
        _ => {
            let mut found = false;
            node.for_each_child(&mut |c| {
                if !found && may_bind_static(c) {
                    found = true;
                }
            });
            found
        }
    })
}

// CR claude for claude: [perf/high] An unrelated call in the same block takes native
// code away. A block inside a function splits what is left of the instance cap in half
// for its two calls, so three functions down a statement has 1,023 of the 8,192, and
// the half its neighbour did not use comes back too late. A scene of eight cubes from
// the helpers of (rev1229-44) takes 5.8 s, against 0.4 s on 381c57248, and with 2,000
// passes runs out of 8 GB; `#[native]` over a tree of 1,030 instances is refused, and
// is accepted with `let b = x` for `let b = t0(x)`. netidx-admin's `app()` is 4,272
// instances alone, and beside one `str::to_upper(title)` loses 828 of them. (D109) is a
// cap for a statement, not a share of one. Inside an instantiation draw from the one
// budget in order (`typecheck_in_order`): the waves run two statements at a time and
// the split, `fork_wave` and `stmt_par_depth` can go. Tried: both programs are as
// before. No test puts a tree under the cap inside nested blocks. `CompileCtx::fork`
// and `fork_preserving_budget` also have the same body. probe:
// design/review-2026-12-26/repro/rev1230-10-instance-cap-split-slow.gx,
// rev1230-10-instance-cap-split-native-refused.gx (rev1230-10)
/// Elaborate a body's statements (`typecheck1`) in [`evaluation_order`],
/// each in a compile task forked from
/// the body's state before any runs: no statement's elaboration reads
/// another's. The tasks join in order; the first error in order is the
/// body's. A bind at run time elaborates them in order on its own
/// thread: an activation's body is small, and waking the pool for it
/// costs more than its work. Inside a function instantiation, call-bearing
/// statements run in deterministic waves with disjoint slices of the
/// remaining per-statement instance budget so total static instances never
/// exceed the cap regardless of task scheduling.
pub(crate) fn typecheck1_statements(
    ctx: &mut CompileCtx,
    nodes: &mut [Node],
    catches: &[usize],
    module: bool,
) -> Result<()> {
    let order: LPooled<Vec<usize>> = evaluation_order(nodes.len(), catches).collect();
    if order.len() < 2 || RUNTIME_BIND.get() {
        return typecheck_in_order(ctx, nodes, catches, module, typecheck1_statement);
    }
    if ctx.resolving_lambdas.lock().is_empty() {
        let mut slots: LPooled<Vec<Option<&mut Node>>> =
            nodes.iter_mut().map(Some).collect();
        let work: LPooled<Vec<(&mut Node, CompileCtx)>> = order
            .iter()
            .map(|i| {
                let n = slots[*i].take().expect("an order visits each once");
                (n, ctx.fork())
            })
            .collect();
        return check_in_tasks(ctx, work, module, typecheck1_statement);
    }
    let call_stmts = order.iter().filter(|&&i| may_bind_static(&nodes[i])).count();
    if call_stmts <= 1 {
        return typecheck_in_order(ctx, nodes, catches, module, typecheck1_statement);
    }
    let mut slots: LPooled<Vec<Option<&mut Node>>> = nodes.iter_mut().map(Some).collect();
    let mut wave: LPooled<Vec<(&mut Node, bool)>> = LPooled::take();
    let mut wave_calls = 0usize;
    let flush = |ctx: &mut CompileCtx,
                 wave: &mut Vec<(&mut Node, bool)>,
                 wave_calls: &mut usize|
     -> Result<()> {
        if wave.is_empty() {
            return Ok(());
        }
        let calls = mem::take(wave_calls);
        if calls <= 1 {
            for (n, _) in wave.drain(..) {
                let r = typecheck1_statement(n, ctx);
                statement_result(r, n, module)?;
            }
            return Ok(());
        }
        let share = ctx.stmt_budget() / calls;
        let depth = ctx.stmt_par_depth().saturating_add(1);
        let work: LPooled<Vec<(&mut Node, CompileCtx)>> = wave
            .drain(..)
            .map(|(n, has_call)| {
                let budget = if has_call { share } else { 0 };
                (n, ctx.fork_wave(budget, depth))
            })
            .collect();
        check_in_tasks(ctx, work, module, typecheck1_statement)
    };
    for &i in order.iter() {
        let n = slots[i].take().expect("an order visits each once");
        let has_call = may_bind_static(n);
        let budget = ctx.stmt_budget();
        let par_depth = ctx.stmt_par_depth();
        let wave_cap = if budget < 1024 || par_depth >= 3 {
            1
        } else if par_depth < 2 || budget < 2048 {
            2
        } else {
            4
        };
        if wave_cap <= 1 {
            flush(ctx, &mut wave, &mut wave_calls)?;
            let r = typecheck1_statement(n, ctx);
            statement_result(r, n, module)?;
        } else {
            wave.push((n, has_call));
            if has_call {
                wave_calls += 1;
                if wave_calls >= wave_cap {
                    flush(ctx, &mut wave, &mut wave_calls)?;
                }
            }
        }
    }
    flush(ctx, &mut wave, &mut wave_calls)
}

impl Block {
    /// Whether a `catch` covers the block's value, its last child.
    pub(crate) fn value_is_caught(&self) -> bool {
        !self.catches.is_empty()
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let module = bool::decode(buf)?;
        let declared = Option::<ModPath>::decode(buf)?;
        let spec = image::LazySpec::decode(buf)?;
        let children = decode_nodes(ctx, buf)?.into_boxed_slice();
        let catches = decode_catches(buf, children.len())?;
        let runs = Runs::image_decode(buf, children.len())?;
        Ok(Self::with(module, declared, spec, children, catches, runs))
    }
}

impl Block {
    /// Why the block has no value: its last statement's account, or,
    /// where it is what a seq lowered to, its machine's.
    pub(crate) fn explain<'a>(&'a self, cx: &mut Explain<'a>, out: &mut Vec<Because>) {
        cx.lets(self.children.iter());
        let machine = self.children.iter().find_map(|c| match c.view() {
            NodeView::SeqMachine(m) => Some(m),
            _ => None,
        });
        match (machine, self.children.last()) {
            (Some(m), _) => m.explain(cx, self.children.iter(), out),
            (None, Some(last)) => cx.explain(last, out),
            (None, None) => (),
        }
    }
}

impl Update for Block {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        self.children.iter().for_each(f)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        self.children.iter_mut().for_each(f)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Block, buf);
        self.module.encode(buf)?;
        self.declared.encode(buf)?;
        self.spec.encode(buf)?;
        encode_nodes(&self.children, buf)?;
        image::slice_encode(&self.catches, buf)?;
        self.runs.image_encode(buf)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.for_each_child_mut(&mut |c| c.delete(ctx));
        if let Some(scope) = &self.declared {
            ctx.env.clear_names_under(scope, Some(&crate::env::InputHold::default()));
            ctx.env.unbind_lexical_under(scope);
        }
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        if self.catches.is_empty()
            && self.lets.is_none()
            && !Runs::forks(ctx, self.children.len())
        {
            let mut res = TagValue::phantom_ref();
            for n in &mut self.children {
                if ctx.control.interrupted() {
                    return TagValue::phantom_ref();
                }
                res = n.update(ctx);
            }
            return if self.module { TagValue::phantom_ref() } else { res };
        }
        let res = self.runs.update(ctx, &mut self.children, &self.catches, self.module);
        if Lets::take_mark(&self.lets) {
            match self.module {
                true => {
                    self.reraised = true;
                    self.around.iter().for_each(Lets::mark)
                }
                false => self.take_back_reraised(ctx),
            }
        }
        match res {
            Some(tv) if !self.module => self.resident.set(tv),
            _ => TagValue::phantom_ref(),
        }
    }

    fn typ(&self) -> &Type {
        self.children.last().map(|n| n.typ()).unwrap_or(Type::BOTTOM)
    }

    fn zonk_types(&mut self, _memo: &mut crate::typ::ZonkMemo) {}

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        typecheck0_statements(ctx, &mut self.children, &self.catches, self.module)
    }

    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut lambda::InstanceTypes,
    ) -> Result<()> {
        typecheck_in_order(
            ctx,
            &mut self.children,
            &self.catches,
            self.module,
            |n, ctx| n.typecheck0_instance(ctx, types),
        )
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        typecheck1_statements(ctx, &mut self.children, &self.catches, self.module)
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn try_spec(&self) -> std::result::Result<&Expr, netidx_core::pack::PackError> {
        self.spec.try_get_arc().map(|e| &**e)
    }

    fn spec_id_if_loaded(&self) -> Option<ExprId> {
        self.spec.id_if_loaded()
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::Block(self)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        if self.module {
            // a module's binds must publish to the persistent env; fused
            // into a parent region they would become SSA locals
            bail!("emit_clif: module statement is structure, not computation")
        }
        emit_block_node(cx, &self.children)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_each(ctx, self.children.iter_mut(), |n, _, ctx| fuse(n, ctx))?;
        Ok(None)
    }
}
