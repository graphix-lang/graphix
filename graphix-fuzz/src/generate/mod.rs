//! Type-directed program generation from scratch. `gen_typed(ctx, ty,
//! …)` emits a graphix expression of type `ty` from in-scope bindings
//! and literals, so every program typechecks by construction. Programs
//! are emitted as text. Bindings deliberately rebind visible names and
//! collide with names from other scopes. Generated values are
//! deterministic, and a program keeps the oracle's `Exact` tier except
//! where a template says otherwise: an async reader lowers it to
//! `FinalValues`, an async reader beside a `<-` to `Excluded`, so a
//! program draws its codec round trips (`GenCfg::p_codecs`) or its
//! `<-` templates, never both.

pub mod await_twin;
pub mod dyn_twin;
mod exprs;
mod funcs;
mod modules;
pub mod on_twin;
mod patterns;
pub mod reactive;
pub mod twin;
mod types;

pub use types::GenType;
use types::I64;

use crate::mutate::Rng;

/// What a generated dynamic module's sig imports: every package a
/// generated body can reach.
const BODY_PACKAGES: &str =
    "use core; use array; use str; use map; use list; use re; use sys::time;";

/// Feature probabilities and limits for one generation profile. All
/// randomness flows through the seeded [`Rng`], so a given (cfg, seed)
/// pair always produces the same program text.
#[derive(Debug, Clone)]
pub struct GenCfg {
    /// A new binding reuses a VISIBLE name — a rebind/shadow.
    pub p_shadow: f64,
    /// A new binding reuses a name from the collision pool (any name
    /// ever used for a binding in the program, visible or not) —
    /// creates same-name locals across unrelated scopes.
    pub p_collision: f64,
    /// A let carries an explicit type annotation.
    pub p_annotate: f64,
    /// A statement slot emits a lambda binding instead of a value let.
    pub p_lambda: f64,
    /// A lambda is poly (explicit `'a: Number` constraint form) rather
    /// than fully typed.
    pub p_poly: f64,
    /// A statement slot emits the bare-unannotated-lambda template: the
    /// lambda is generalized, and each of its two call sites, at distinct
    /// numeric types, takes its own instance.
    pub p_bare: f64,
    /// A poly lambda is immediately called at two distinct numeric types.
    pub p_mono_pair: f64,
    /// A typed lambda's body is a block with a collision-prone local.
    pub p_body_block: f64,
    /// A typed lambda takes labeled params (required or defaulted).
    pub p_labeled: f64,
    /// A statement slot passes a visible labeled lambda to a wrapper
    /// that calls it through a view of its type.
    pub p_labeled_hof: f64,
    /// A statement slot emits a polymorphic HOF with optional labeled defaults
    /// or a `select` over `fn` types.
    pub p_poly_hof: f64,
    /// A statement slot emits a terminating `let rec` + call.
    pub p_rec: f64,
    /// A statement slot emits the whole shadowed-lambda-name template.
    pub p_lambda_shadow_template: f64,
    /// A value let binds a TAG-UNION variant (always annotated — a
    /// bare variant literal's type is its single tag).
    pub p_variant: f64,
    /// A statement slot emits the error-arm-lambda template (a select
    /// merging an ok arm with `error(...)` as a lambda's return) plus a
    /// consumed call.
    pub p_error_lambda: f64,
    /// A statement slot emits a `catch(e) <handler>` installation
    /// covering the rest of the block.
    pub p_catch: f64,
    /// A statement slot emits a module: wrapper file sections whose
    /// public lambdas enter the callable vocabulary as `m{i}::f`.
    pub p_module: f64,
    /// A generated module carries an abstract-type round-trip
    /// (`type T;` in the interface, hidden concrete def in the impl).
    pub p_abstract: f64,
    /// A generated module omits its `.gxi` entirely (bare module —
    /// everything public).
    pub p_bare_module: f64,
    /// A statement slot emits a dynamic module (raw-string source
    /// compiled at runtime against a sig, consumed through the status gate).
    pub p_dynmod: f64,
    /// A statement slot emits a REFERENCE group (`let r = &v`, tuple
    /// storage, `*r <- lit` write-through).
    pub p_ref: f64,
    /// A statement slot builds and consumes a value of a shape
    /// `random_type` never draws (see [`funcs::gen_shape_template`]).
    pub p_shape: f64,
    /// A statement slot builds a union of runtime forms and passes it
    /// through generated functions (see [`funcs::gen_union_flow`]).
    pub p_union: f64,
    /// A statement slot emits sibling calls of one `queuefn` wrapper, the
    /// ORDERED builtin: they never fork.
    pub p_queuefn: f64,
    /// A subprogram block carries `#[serial]`.
    pub p_serial: f64,
    /// Statement slots per program: a geometric count with mean
    /// max_lets/2, capped at min(4 * max_lets, 48) (template slots may
    /// emit several statements).
    pub max_lets: usize,
    /// Depth passed to `random_type` for value-let and tail types.
    pub type_depth: usize,
    /// A statement slot embeds a whole generated subprogram as a typed
    /// block value (`let v: T = { …; tail: T }`); 50/50 the inner block
    /// shares the outer scope vs generating closed.
    pub p_subprogram: f64,
    /// Remaining nesting budget for subprogram slots (decremented per
    /// level; 0 disables the arm).
    pub subprogram_depth: usize,
    /// A program round-trips data through the json/toml/pack codecs; it
    /// then emits no `<-` template.
    pub p_codecs: f64,
}

impl Default for GenCfg {
    fn default() -> Self {
        GenCfg {
            p_shadow: 0.25,
            p_collision: 0.15,
            p_annotate: 0.3,
            p_lambda: 0.30,
            p_poly: 0.4,
            p_bare: 0.05,
            p_mono_pair: 0.5,
            p_body_block: 0.4,
            p_labeled: 0.7,
            p_labeled_hof: 0.3,
            p_poly_hof: 0.04,
            p_rec: 0.07,
            p_lambda_shadow_template: 0.05,
            p_variant: 0.08,
            p_error_lambda: 0.06,
            p_catch: 0.07,
            p_module: 0.12,
            p_abstract: 0.45,
            p_bare_module: 0.2,
            p_dynmod: 0.08,
            p_ref: 0.10,
            p_shape: 0.13,
            p_union: 0.03,
            p_queuefn: 0.03,
            p_serial: 0.1,
            max_lets: 6,
            type_depth: 2,
            p_subprogram: 0.10,
            subprogram_depth: 2,
            p_codecs: 0.1,
        }
    }
}

/// The big profile: 4x the statement slots, more modules per program,
/// one level deeper types.
pub fn big_cfg() -> GenCfg {
    GenCfg { max_lets: 24, p_module: 0.2, type_depth: 3, ..GenCfg::default() }
}

/// Which bug-class shapes one generated program contains; the
/// shape-presence gate asserts each stays reachable at a healthy rate.
#[derive(Debug, Default, Clone, Copy)]
pub struct GenStats {
    /// Subprogram (nested typed block) slots emitted.
    pub subprograms: usize,
    /// A lambda name was rebound (organically or via the template).
    pub lambda_rebind: bool,
    /// A poly lambda got call sites at two distinct numeric types.
    pub mono_pair: bool,
    /// A lambda-body local reused a name bound elsewhere in the program.
    pub collision_local: bool,
    /// A `let rec` was emitted.
    pub rec: bool,
    /// A typed lambda with labeled params was emitted.
    pub labeled_fn: bool,
    /// A labeled lambda was passed to a wrapper through a view.
    pub labeled_hof: bool,
    /// The error-arm-lambda template was emitted.
    pub error_lambda: bool,
    /// A module (wrapper file sections) was emitted.
    pub module: bool,
    /// A dynamic module was emitted.
    pub dynamic_module: bool,
    /// A module interface carried a composite (non-scalar) param or
    /// return type.
    pub composite_iface: bool,
    /// A module body called an EARLIER module's public fn.
    pub cross_module_call: bool,
    /// An abstract T entered the vocabulary as a first-class value.
    pub abstract_value: bool,
    /// A parameterized abstract `B<i64>` entered the vocabulary.
    pub abstract_param: bool,
    /// A module declared a trait, implemented it for its abstract T,
    /// and exported a trait-bounded generic — both callable from MAIN.
    pub trait_call: bool,
    /// A module implements `Eq`/`Display` for its abstract type and
    /// compares/prints it.
    pub core_trait: bool,
    /// A module declared a second abstract implementing the same trait
    /// and exported a union-self fn.
    pub trait_union: bool,
    /// A trait-bounded HOF over `Array<'a: Tr>`.
    pub bounded_hof: bool,
    /// A union of runtime forms read by type tests (a shape template).
    pub kind_union: bool,
    /// Results bound to a let and a typed parameter (a shape template).
    pub result_let: bool,
    /// A union of runtime forms passed to and returned from generated
    /// functions, stored, and read by a type-test select.
    pub union_flow: bool,
    /// The module trait implemented for a primitive and generically over
    /// `Array<'a>`, dispatched at nested arrays.
    pub generic_impl: bool,
    /// A Collection-generic fn (`|c: Collection|`) registered at
    /// several constructor types.
    pub collection_generic: bool,
    /// A module exported a non-fn `val` constant.
    pub iface_const: bool,
    /// A module fn impl carried NO return annotation (interface-checked
    /// inference).
    pub unannotated_ret: bool,
    /// A reference shape was emitted (`&`/`*`/ref param/`*r <-`).
    pub ref_op: bool,
    /// A reference was minted to a select arm's own `let`.
    pub ref_in_arm: bool,
    /// A reference was minted to a callback slot's parameter.
    pub ref_in_slot: bool,
    /// A shape template was emitted (primitive union, option of a
    /// composite, nested variant, recursive typedef).
    pub shape: bool,
    /// A `use super::{…}` header, an inline `super::`/`package::`
    /// spelling, a main-scope item import, a rename, or a module glob.
    pub use_vocab: bool,
    /// `&mut` stored in structs/tuples/closures or wrapped in `MutBox<'a>`.
    pub escaping_mut_ref: bool,
    /// Contravariant or invariant parametric typedefs (`Consumer<'a>`, `MutBox<'a>`).
    pub variance_typedef: bool,
    /// Nested mutually recursive typedef union matched in `select`.
    pub nested_rec_typedef: bool,
    /// Symmetric reference-vs-array-union equality (`&v == [&v]` / `[&v] == &v`).
    pub ref_union_eq: bool,
    /// Polymorphic HOF with optional labeled defaults or `select` over `fn` types.
    pub poly_opt_hof: bool,
    /// Parameterized `Abstract<'a>` with `impl Cast`, `impl Eq`/`Ord` map keys,
    /// and `cast<Box<T>>(any)`.
    pub param_abstract_cast: bool,
    /// Sibling module with deferred or cross-module `select`.
    pub cross_module_select: bool,
    /// Two-hop typedef alias as a trait implementation target.
    pub alias_trait_target: bool,
    /// Constructor trait with optional labeled / reordered arguments and positional self.
    pub ctor_labeled_trait: bool,
    /// Dynamic module `sig` with opaque abstract type and forward-referenced typedefs.
    pub dyn_sig_typedef: bool,
    /// `list::fold` or `map::fold` containing a direct recursive self-call.
    pub fold_self_call: bool,
    /// Fold (`array::fold`/`list::fold`/`map::fold`) with `never()` initializer.
    pub fold_bottom_init: bool,
    /// `[bool, Error<`E>]` consumed by `?` and `$` (plus `NoError`-bounded `?`).
    pub bool_err_qop: bool,
    /// Nested partial struct pattern (`{ b, .. }`) over a multi-layout struct union.
    pub nested_partial_struct: bool,
    /// Shadowed free-variable or polymorphic closures passed to dynamic HOFs.
    pub shadowed_dyn_hof: bool,
}

/// `src` as a raw string literal, verbatim: a generated body can hold
/// both `\\` and `\[`, so its hashes outnumber any run in it.
fn raw_string(src: &str) -> String {
    let mut hashes = String::from("#");
    while src.contains(&format!("\"{hashes}")) {
        hashes.push('#');
    }
    format!("r{hashes}\"{src}\"{hashes}")
}

/// `let {status} = mod {name} dynamic {..}`, its source the expression
/// `source`.
fn dynamic_module(
    status: &str,
    name: &str,
    imports: &str,
    sig: &str,
    source: &str,
) -> String {
    format!(
        "let {status} = mod {name} dynamic {{ sig {{ {imports} {sig} }}; source {source} }}"
    )
}

/// `let {v} = ..`: `call` once the module behind `status` loaded, else
/// `fallback`.
fn dynamic_module_use(v: &str, status: &str, fallback: &str, call: &str) -> String {
    format!(
        "let {v} = select {status} {{ error as _ => {fallback}, null as _ => {call} }}"
    )
}

pub(crate) fn chance(rng: &mut Rng, p: f64) -> bool {
    (rng.below(1000) as f64) < p * 1000.0
}

/// What a name in scope is bound to.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum Entry {
    /// A value of the typed vocabulary declared in the current module.
    Val(GenType),
    /// A value imported from another module (readable, not writable).
    Foreign(GenType),
    /// An explicitly-polymorphic numeric lambda, callable with all args
    /// at any one numeric type; the result type follows the argument type.
    Poly { arity: usize },
    /// A name bound outside the typed vocabulary (a rec lambda in its own
    /// body, a wrapper): it masks what it shadows and matches nothing.
    Opaque,
}

#[derive(Clone)]
pub(crate) struct GenCtx {
    /// In-scope bindings in declaration order. Lookups scan in reverse
    /// and take the first hit per name, so a name rebound at a different
    /// type never produces a reference at the dead earlier type.
    vars: Vec<(String, Entry)>,
    /// Every name ever used for a binding, visible or not: the pool
    /// targeted collisions draw from.
    collision_pool: Vec<String>,
    next: usize,
    /// Inside a seq body, where a `catch` is refused.
    no_catch: bool,
    /// The program round-trips data through the codecs (`GenCfg::p_codecs`).
    codecs: bool,
}

fn is_type_keyword(name: &str) -> bool {
    matches!(name, "v32" | "v64")
}

impl GenCtx {
    fn new() -> Self {
        GenCtx {
            vars: Vec::new(),
            collision_pool: Vec::new(),
            next: 0,
            no_catch: false,
            codecs: false,
        }
    }

    /// Clone `self` for a nested callback or lambda body, where `catch` is
    /// allowed even if the enclosing expression is a seq step.
    fn for_callback(&self) -> Self {
        let mut inner = self.clone();
        inner.no_catch = false;
        inner
    }

    fn names_function(&self, name: &str) -> bool {
        matches!(
            self.visible_entry(name),
            Some(Entry::Val(GenType::Fn { .. }) | Entry::Poly { .. })
        )
    }

    fn fresh(&mut self) -> String {
        loop {
            let n = format!("v{}", self.next);
            self.next += 1;
            if !is_type_keyword(&n) {
                return n;
            }
        }
    }

    /// Choose the name for a new binding: a visible name (shadow), a
    /// collision-pool name, or a fresh one. The caller pushes the
    /// binding AFTER generating its RHS, so the RHS sees the old
    /// binding (`let x = x + 1` works and is generated on purpose).
    fn name_for_bind(&mut self, rng: &mut Rng, cfg: &GenCfg) -> String {
        if chance(rng, cfg.p_shadow) {
            let names = self.visible_names();
            if !names.is_empty() {
                return names[rng.below(names.len())].to_string();
            }
        }
        if chance(rng, cfg.p_collision) && !self.collision_pool.is_empty() {
            return self.collision_pool[rng.below(self.collision_pool.len())].clone();
        }
        self.fresh()
    }

    /// A collision-pool name (30%) or a fresh one, redrawn fresh while
    /// `taken` refuses it.
    fn name_avoiding(
        &mut self,
        rng: &mut Rng,
        taken: impl Fn(&GenCtx, &str) -> bool,
    ) -> String {
        let mut n = if rng.below(10) < 3 && !self.collision_pool.is_empty() {
            self.collision_pool[rng.below(self.collision_pool.len())].clone()
        } else {
            self.fresh()
        };
        while taken(self, &n) {
            n = self.fresh();
        }
        n
    }

    fn push(&mut self, name: String, ty: GenType) {
        self.push_entry(name, Entry::Val(ty))
    }

    fn push_foreign(&mut self, name: String, ty: GenType) {
        self.push_entry(name, Entry::Foreign(ty))
    }

    fn push_entry(&mut self, name: String, entry: Entry) {
        // path-qualified module callables are reference-only vocabulary
        if !name.contains("::") && !self.collision_pool.contains(&name) {
            self.collision_pool.push(name.clone());
        }
        self.vars.push((name, entry));
    }

    /// Distinct visible names, innermost first: shadow candidates, so
    /// path-qualified module callables are excluded.
    fn visible_names(&self) -> Vec<&str> {
        let mut out: Vec<&str> = Vec::new();
        for (n, _) in self.vars.iter().rev() {
            if !n.contains("::") && !out.contains(&n.as_str()) {
                out.push(n.as_str());
            }
        }
        out
    }

    /// What `name` currently resolves to, if bound.
    fn visible_entry(&self, name: &str) -> Option<&Entry> {
        self.vars.iter().rev().find(|(n, _)| n == name).map(|(_, e)| e)
    }

    fn in_collision_pool(&self, name: &str) -> bool {
        self.collision_pool.iter().any(|n| n == name)
    }

    /// Scope bracket for lambda bodies / blocks / arms: bindings pushed
    /// after `mark()` are dropped by `truncate(mark)`. The collision
    /// pool keeps them on purpose.
    fn mark(&self) -> usize {
        self.vars.len()
    }

    fn truncate(&mut self, mark: usize) {
        self.vars.truncate(mark);
    }

    /// The visible bindings, innermost first: the last binding of a plain
    /// name wins; a path-qualified name is never shadowed, so each of its
    /// entries (one per type a generic callable is registered at) stays.
    fn visible_entries(&self) -> Vec<(&str, &Entry)> {
        let mut seen: Vec<&str> = Vec::new();
        let mut out = Vec::new();
        for (n, e) in self.vars.iter().rev() {
            if !n.contains("::") {
                if seen.contains(&n.as_str()) {
                    continue;
                }
                seen.push(n.as_str());
            }
            out.push((n.as_str(), e));
        }
        out
    }

    /// The visible values, innermost first (see [`Self::visible_entries`]).
    fn visible_values(&self) -> Vec<(&str, &GenType)> {
        self.visible_entries()
            .into_iter()
            .filter_map(|(n, e)| match e {
                Entry::Val(t) | Entry::Foreign(t) => Some((n, t)),
                Entry::Poly { .. } | Entry::Opaque => None,
            })
            .collect()
    }

    /// The visible values declared in the current module (writable via
    /// `<-` or `&mut`).
    fn local_values(&self) -> Vec<(&str, &GenType)> {
        self.visible_entries()
            .into_iter()
            .filter_map(|(n, e)| match e {
                Entry::Val(t) if !n.contains("::") => Some((n, t)),
                _ => None,
            })
            .collect()
    }

    /// Visible bindings of type `ty`.
    fn vars_of(&self, ty: &GenType) -> Vec<&str> {
        self.visible_values()
            .into_iter()
            .filter_map(|(n, t)| (t == ty).then_some(n))
            .collect()
    }

    /// Visible same-module bindings of type `ty`.
    fn local_vars_of(&self, ty: &GenType) -> Vec<&str> {
        self.local_values()
            .into_iter()
            .filter_map(|(n, t)| (t == ty).then_some(n))
            .collect()
    }

    /// Visible typed lambdas returning `ty` (a lambda name shadowed by
    /// a value is NOT callable), with their labels and positionals.
    fn fns_returning(
        &self,
        ty: &GenType,
    ) -> Vec<(&str, Vec<types::Label>, Vec<GenType>)> {
        self.visible_values()
            .into_iter()
            .filter_map(|(n, t)| match t {
                GenType::Fn { labels, params, ret } if **ret == *ty => {
                    Some((n, labels.clone(), params.clone()))
                }
                _ => None,
            })
            .collect()
    }

    /// Visible poly lambdas.
    fn poly_fns(&self) -> Vec<(&str, usize)> {
        self.visible_entries()
            .into_iter()
            .filter_map(|(n, e)| match e {
                Entry::Poly { arity } => Some((n, *arity)),
                _ => None,
            })
            .collect()
    }
}

/// Generate one complete program: ~15% draw the big profile
/// ([`big_cfg`]), the rest the default.
pub fn gen_program(rng: &mut Rng) -> String {
    let cfg = if chance(rng, 0.15) { big_cfg() } else { GenCfg::default() };
    gen_program_stats(&cfg, rng).0
}

/// Generate one complete program: a run of statement slots whose values
/// reference (and rebind) earlier bindings, plus a tail expression. Also
/// reports which bug-class shapes the program contains.
pub fn gen_program_stats(cfg: &GenCfg, rng: &mut Rng) -> (String, GenStats) {
    let mut ctx = GenCtx::new();
    ctx.codecs = chance(rng, cfg.p_codecs);
    let mut stats = GenStats::default();
    let mut files: Vec<(String, String)> = Vec::new();
    let stmts = gen_slots(&mut ctx, rng, cfg, &mut stats, Some(&mut files));
    let mut stmts = stmts;
    stmts.extend(observe(&ctx, 0));
    let tail_ty = types::random_type(rng, cfg.type_depth);
    let tail = patterns::maybe_select(&ctx, rng, &tail_ty, 3)
        .unwrap_or_else(|| exprs::gen_typed(&ctx, rng, &tail_ty, 3));
    let prog = if stmts.is_empty() {
        tail
    } else {
        format!("{{ {}; {} }}", stmts.join("; "), tail)
    };
    let prog = if files.is_empty() { prog } else { crate::files::render(&prog, &files) };
    (prog, stats)
}

/// Geometric slot draw: P(stop) = 1/(mean+1) per step, capped, so long
/// dataflow chains appear organically without a separate profile.
pub(crate) fn geo_slots(rng: &mut Rng, mean: usize, cap: usize) -> usize {
    let mut n = 0;
    while n < cap && rng.below(mean + 1) != 0 {
        n += 1;
    }
    n
}

/// One run of statement slots. `files` present = top level (module arms
/// enabled; `mod` statements only parse at the program's top level);
/// `None` = a nested subprogram block.
fn gen_slots(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    cfg: &GenCfg,
    stats: &mut GenStats,
    mut files: Option<&mut Vec<(String, String)>>,
) -> Vec<String> {
    let mut stmts = Vec::new();
    let mut nmodules = 0usize;
    let mut ndynmods = 0usize;
    let nslots = geo_slots(rng, (cfg.max_lets / 2).max(1), (cfg.max_lets * 4).min(48));
    for _ in 0..nslots {
        if files.is_some() && chance(rng, cfg.p_module) {
            let m = modules::gen_module(ctx, rng, cfg, stats, nmodules);
            nmodules += 1;
            files.as_deref_mut().unwrap().extend(m.files);
            stmts.extend(m.stmts);
        } else if files.is_some() && chance(rng, cfg.p_dynmod) {
            let n = ndynmods;
            ndynmods += 1;
            stmts.extend(modules::gen_dynamic_module(ctx, rng, cfg, stats, n));
        } else if cfg.subprogram_depth > 0 && chance(rng, cfg.p_subprogram) {
            stmts.push(gen_subprogram_stmt(ctx, rng, cfg, stats));
        } else if !ctx.codecs && chance(rng, cfg.p_ref) {
            stmts.extend(funcs::gen_ref_stmts(ctx, rng, cfg, stats));
        } else if !ctx.codecs && chance(rng, cfg.p_queuefn) {
            stmts.extend(funcs::gen_queuefn_siblings(ctx, rng));
        } else if chance(rng, cfg.p_union) {
            stmts.extend(funcs::gen_union_flow(ctx, rng, cfg, stats));
        } else if chance(rng, cfg.p_shape) {
            stmts.extend(funcs::gen_shape_template(ctx, rng, stats));
        } else if chance(rng, cfg.p_rec) {
            stmts.extend(funcs::gen_rec_lambda(ctx, rng, cfg, stats));
        } else if chance(rng, cfg.p_error_lambda) {
            stmts.extend(funcs::gen_error_arm_lambda(ctx, rng, cfg, stats));
        } else if !ctx.codecs && chance(rng, cfg.p_catch) {
            stmts.extend(funcs::gen_catch_slot(ctx, rng));
        } else if chance(rng, cfg.p_labeled_hof)
            && let hof = funcs::gen_labeled_hof(ctx, rng, cfg, stats)
            && !hof.is_empty()
        {
            stmts.extend(hof);
        } else if chance(rng, cfg.p_poly_hof) {
            stmts.extend(funcs::gen_poly_opt_hof(ctx, rng, stats));
        } else if chance(rng, cfg.p_lambda_shadow_template) {
            stmts.extend(funcs::gen_shadowed_lambda_template(ctx, rng, cfg, stats));
        } else if chance(rng, cfg.p_bare) {
            stmts.extend(funcs::gen_bare_lambda(ctx, rng, cfg));
        } else if chance(rng, cfg.p_lambda) {
            if chance(rng, cfg.p_poly) {
                stmts.extend(funcs::gen_poly_lambda(ctx, rng, cfg, stats));
            } else {
                stmts.extend(funcs::gen_typed_lambda(ctx, rng, cfg, stats));
            }
        } else {
            let variant = chance(rng, cfg.p_variant);
            let ty = if variant {
                types::random_variant(rng, 1)
            } else {
                let reusable: Vec<GenType> = ctx
                    .visible_values()
                    .into_iter()
                    .filter_map(|(_, t)| match t {
                        GenType::Struct(_)
                        | GenType::Array(_)
                        | GenType::List(_)
                        | GenType::Tuple(_)
                        | GenType::Map { .. } => Some(t.clone()),
                        _ => None,
                    })
                    .collect();
                if !reusable.is_empty() && rng.below(3) == 0 {
                    reusable[rng.below(reusable.len())].clone()
                } else {
                    types::random_type(rng, cfg.type_depth)
                }
            };
            let val = patterns::maybe_select(ctx, rng, &ty, 3)
                .unwrap_or_else(|| exprs::gen_typed(ctx, rng, &ty, 3));
            let name = ctx.name_for_bind(rng, cfg);
            let must =
                variant || ty.contains_nullable() || matches!(ty, GenType::Union(_));
            let stmt = if must || chance(rng, cfg.p_annotate) {
                format!("let {name}: {} = {val}", ty.render())
            } else {
                format!("let {name} = {val}")
            };
            stmts.push(stmt);
            ctx.push(name.clone(), ty.clone());
            // a variant value is usually read by a select that covers
            // its tags exactly, no wildcard (must-reject family 5 widens it)
            if let GenType::Variant(tags) = &ty
                && chance(rng, 0.5)
            {
                let sel =
                    patterns::full_coverage_select(ctx, rng, &name, &ty, tags, &I64, 2);
                let s = ctx.fresh();
                stmts.push(format!("let {s} = {sel}"));
                ctx.push(s, I64);
            }
            if let GenType::Union(members) = &ty
                && chance(rng, 0.5)
            {
                let sel = patterns::union_select(ctx, rng, &name, members, &I64, 2);
                let s = ctx.fresh();
                stmts.push(format!("let {s} = {sel}"));
                ctx.push(s, I64);
            }
        }
    }
    stmts
}

/// A subprogram slot: a nested generated block bound as a typed value,
/// either sharing the outer scope or generated closed in a fresh ctx.
/// Module arms are disabled inside and the nesting budget decrements.
fn gen_subprogram_stmt(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    cfg: &GenCfg,
    stats: &mut GenStats,
) -> String {
    stats.subprograms += 1;
    let ty = types::random_type(rng, cfg.type_depth);
    let mut inner_cfg = cfg.clone();
    inner_cfg.subprogram_depth = cfg.subprogram_depth - 1;
    inner_cfg.max_lets = (cfg.max_lets / 2).max(2);
    let block = if chance(rng, 0.5) {
        let mark = ctx.mark();
        let b = gen_block(ctx, rng, &inner_cfg, stats, &ty);
        ctx.truncate(mark);
        b
    } else {
        let mut inner = GenCtx::new();
        inner.next = ctx.next;
        inner.codecs = ctx.codecs;
        let b = gen_block(&mut inner, rng, &inner_cfg, stats, &ty);
        ctx.next = inner.next;
        b
    };
    let serial = if chance(rng, cfg.p_serial) { "#[serial] " } else { "" };
    let name = ctx.name_for_bind(rng, cfg);
    let stmt = format!("let {name}: {} = {serial}{block}", ty.render());
    ctx.push(name, ty);
    stmt
}

/// A `println` of every printable value bound since `mark` and still
/// visible, so a wrong value in a statement the tail never reads diverges
/// on stdout (a bottom binding prints nothing).
fn observe(ctx: &GenCtx, mark: usize) -> Vec<String> {
    let mut seen: Vec<&str> = Vec::new();
    let mut out = Vec::new();
    for (n, e) in ctx.vars[mark..].iter().rev() {
        if n.contains("::") || seen.contains(&n.as_str()) {
            continue;
        }
        seen.push(n);
        if let Entry::Val(t) = e
            && t.printable()
        {
            // a reference prints as `&ref` whatever it names: print its target
            let deref = if matches!(t, GenType::Ref { .. }) { "*" } else { "" };
            out.push(format!("println(\"[{deref}{n}]\")"));
        }
    }
    out.reverse();
    out
}

/// A nested block with a required tail type. Zero slots degenerates to a
/// bare typed expression (a block needs two or more elements).
fn gen_block(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    cfg: &GenCfg,
    stats: &mut GenStats,
    tail_ty: &GenType,
) -> String {
    let mark = ctx.mark();
    let mut stmts = gen_slots(ctx, rng, cfg, stats, None);
    stmts.extend(observe(ctx, mark));
    let tail = patterns::maybe_select(ctx, rng, tail_ty, 3)
        .unwrap_or_else(|| exprs::gen_typed(ctx, rng, tail_ty, 3));
    if stmts.is_empty() { tail } else { format!("{{ {}; {} }}", stmts.join("; "), tail) }
}

#[cfg(test)]
mod test {
    use super::*;

    /// Same seed → byte-identical program stream.
    #[test]
    fn determinism() {
        let mut a = Rng::new(0xfeed);
        let mut b = Rng::new(0xfeed);
        for _ in 0..50 {
            assert_eq!(gen_program(&mut a), gen_program(&mut b));
        }
    }

    /// A reference binding is observed through its target.
    #[test]
    fn observe_prints_a_reference_target() {
        let mut ctx = GenCtx::new();
        ctx.push("r".into(), GenType::Ref { inner: Box::new(I64), mutable: true });
        ctx.push("x".into(), I64);
        assert_eq!(observe(&ctx, 0), ["println(\"[*r]\")", "println(\"[x]\")"]);
    }

    /// The let-bound names of a generated program, in order, extracted
    /// from the text (names are always `v<digits>` or pool reuses).
    fn let_names(prog: &str) -> Vec<&str> {
        prog.split("let ")
            .skip(1)
            .filter_map(|rest| {
                let end = rest.find([' ', ':'])?;
                Some(&rest[..end])
            })
            .collect()
    }

    /// Labeled lambdas and labeled lambdas passed through a view reach
    /// a campaign.
    #[test]
    fn labeled_presence() {
        let mut rng = Rng::new(0x1abe);
        let cfg = GenCfg::default();
        let (mut labeled, mut hof, mut defined) = (0usize, 0usize, 0usize);
        const N: usize = 1000;
        for _ in 0..N {
            let (p, stats) = gen_program_stats(&cfg, &mut rng);
            labeled += stats.labeled_fn as usize;
            hof += stats.labeled_hof as usize;
            defined += p.contains(" = |#") as usize;
        }
        assert!(labeled * 100 / N >= 10, "labeled lambdas in {labeled}/{N}");
        assert!(hof * 100 / N >= 2, "labeled views in {hof}/{N}");
        assert!(defined * 100 / N >= 10, "labeled definitions in {defined}/{N}");
    }

    /// filter_map callbacks that keep a payload as `` `Keep(..) `` reach
    /// a campaign.
    #[test]
    fn keep_presence() {
        let mut rng = Rng::new(0x4ee9);
        const N: usize = 2000;
        let keeps =
            (0..N).filter(|_| gen_program(&mut rng).contains("=> `Keep(")).count();
        assert!(keeps >= 3, "`Keep bodies in {keeps}/{N}");
    }

    /// References minted to a select arm's own `let` and to a callback
    /// slot's parameter reach a campaign.
    #[test]
    fn minted_ref_presence() {
        let mut rng = Rng::new(0x3ef5);
        let cfg = GenCfg::default();
        let (mut arm, mut slot) = (0usize, 0usize);
        const N: usize = 1000;
        for _ in 0..N {
            let (_, stats) = gen_program_stats(&cfg, &mut rng);
            arm += stats.ref_in_arm as usize;
            slot += stats.ref_in_slot as usize;
        }
        assert!(arm >= 10, "arm-minted refs in {arm}/{N}");
        assert!(slot >= 10, "slot-minted refs in {slot}/{N}");
    }

    /// A healthy fraction of default-profile programs embed a nested
    /// typed block.
    #[test]
    fn subprogram_presence() {
        let mut rng = Rng::new(0xabcd);
        let cfg = GenCfg::default();
        let mut n = 0usize;
        for _ in 0..300 {
            let (_, stats) = gen_program_stats(&cfg, &mut rng);
            n += stats.subprograms;
        }
        assert!(n > 30, "subprogram slots over 300 programs: {n}");
    }

    /// A healthy fraction of default-profile programs contain a rebind.
    #[test]
    fn shadow_presence() {
        let mut rng = Rng::new(1);
        let mut with_rebind = 0;
        const N: usize = 300;
        for _ in 0..N {
            let p = gen_program(&mut rng);
            let names = let_names(&p);
            let mut seen: Vec<&str> = Vec::new();
            let rebind = names.iter().any(|n| {
                if seen.contains(n) {
                    true
                } else {
                    seen.push(n);
                    false
                }
            });
            if rebind {
                with_rebind += 1;
            }
        }
        assert!(
            with_rebind * 100 / N >= 15,
            "only {with_rebind}/{N} programs contain a rebind"
        );
    }

    /// Every tracked bug shape is reachable at a rate a campaign will
    /// exercise.
    #[test]
    fn audit_bug_shapes_reachable() {
        let cfg = GenCfg::default();
        let mut rng = Rng::new(3);
        let (mut rebind, mut mono, mut collision, mut rec, mut errl, mut module) =
            (0, 0, 0, 0, 0, 0);
        let (mut dynmod, mut comp_iface, mut xmod, mut abst) = (0, 0, 0, 0);
        let mut trait_call = 0;
        let mut core_trait = 0;
        let mut trait_union = 0;
        let mut bounded_hof = 0;
        let mut generic_impl = 0;
        let (mut kind_union, mut result_let, mut union_flow) = (0, 0, 0);
        let mut collection_generic = 0;
        let (mut konst, mut unret, mut refop, mut abst_param) = (0, 0, 0, 0);
        let (mut shape, mut use_vocab) = (0, 0);
        const N: usize = 500;
        for _ in 0..N {
            let (_, s) = gen_program_stats(&cfg, &mut rng);
            rebind += s.lambda_rebind as usize;
            mono += s.mono_pair as usize;
            collision += s.collision_local as usize;
            rec += s.rec as usize;
            errl += s.error_lambda as usize;
            module += s.module as usize;
            dynmod += s.dynamic_module as usize;
            comp_iface += s.composite_iface as usize;
            xmod += s.cross_module_call as usize;
            abst += s.abstract_value as usize;
            abst_param += s.abstract_param as usize;
            trait_call += s.trait_call as usize;
            core_trait += s.core_trait as usize;
            trait_union += s.trait_union as usize;
            bounded_hof += s.bounded_hof as usize;
            generic_impl += s.generic_impl as usize;
            kind_union += s.kind_union as usize;
            result_let += s.result_let as usize;
            union_flow += s.union_flow as usize;
            collection_generic += s.collection_generic as usize;
            konst += s.iface_const as usize;
            unret += s.unannotated_ret as usize;
            refop += s.ref_op as usize;
            shape += s.shape as usize;
            use_vocab += s.use_vocab as usize;
        }
        for (what, n) in [
            ("lambda rebind (bug 1)", rebind),
            ("monomorphization pair (bug 2)", mono),
            ("collision local (bug 3)", collision),
            ("let rec", rec),
            ("error-arm lambda (B5 shape)", errl),
            ("module with interface", module),
            ("dynamic module", dynmod),
            ("composite interface type", comp_iface),
            ("cross-module call", xmod),
            ("first-class abstract value", abst),
            ("parameterized abstract value", abst_param),
            ("trait declared+implemented+called", trait_call),
            ("core Eq/Display implemented+used", core_trait),
            ("trait union dispatch exported", trait_union),
            ("trait-bounded HOF exported", bounded_hof),
            ("generic trait impl dispatched", generic_impl),
            ("union of runtime forms", kind_union),
            ("Result bound before consumed", result_let),
            ("union of runtime forms through functions", union_flow),
            ("Collection-generic fn exported", collection_generic),
            ("exported constant", konst),
            ("unannotated-return impl", unret),
            ("reference op", refop),
            ("shape template", shape),
            ("use vocabulary", use_vocab),
        ] {
            assert!(n * 100 >= N, "{what}: only {n}/{N} programs (<1%)");
        }
    }

    /// A name rebound at a different type is never referenced at its
    /// dead earlier type.
    #[test]
    fn vars_of_last_binding_wins() {
        let mut ctx = GenCtx::new();
        ctx.push("v0".into(), I64);
        ctx.push("v1".into(), I64);
        ctx.push("v0".into(), GenType::Bool);
        assert_eq!(ctx.vars_of(&I64), vec!["v1"]);
        assert_eq!(ctx.vars_of(&GenType::Bool), vec!["v0"]);
        assert_eq!(ctx.visible_names(), vec!["v0", "v1"]);
    }

    #[test]
    fn codecs_programs_are_never_excluded_and_functional_update_fires() {
        let mut rng = Rng::new(42);
        let mut codecs_seen = 0usize;
        let mut with_seen = 0usize;
        for _ in 0..1000 {
            let prog = gen_program(&mut rng);
            let is_codec = prog.contains("json::read")
                || prog.contains("toml::read")
                || prog.contains("pack::read");
            if is_codec {
                codecs_seen += 1;
                assert!(
                    !prog.contains("queuefn("),
                    "codec program drew queuefn template: {prog}"
                );
                if !prog.contains("sys::time") {
                    assert_ne!(
                        crate::oracle_tier(&prog),
                        crate::OracleTier::Excluded,
                        "codec program classified Excluded: {prog}"
                    );
                }
            }
            if prog.contains(" with ") {
                with_seen += 1;
            }
        }
        assert!(codecs_seen > 0, "expected codec programs in 1000 samples");
        assert!(with_seen > 0, "expected struct functional updates in 1000 samples");
    }

    /// Every Wave 4 blind-spot shape is reachable at a healthy campaign rate.
    #[test]
    fn wave4_blind_spots_reachable() {
        let cfg = GenCfg::default();
        let mut rng = Rng::new(0x4a7e);
        let mut counts = [0usize; 15];
        const N: usize = 1200;
        for _ in 0..N {
            let (_, s) = gen_program_stats(&cfg, &mut rng);
            let flags = [
                s.escaping_mut_ref,
                s.variance_typedef,
                s.nested_rec_typedef,
                s.ref_union_eq,
                s.poly_opt_hof,
                s.param_abstract_cast,
                s.cross_module_select,
                s.alias_trait_target,
                s.ctor_labeled_trait,
                s.dyn_sig_typedef,
                s.fold_self_call,
                s.fold_bottom_init,
                s.bool_err_qop,
                s.nested_partial_struct,
                s.shadowed_dyn_hof,
            ];
            for (c, f) in counts.iter_mut().zip(flags) {
                *c += f as usize;
            }
        }
        let names = [
            "escaping &mut",
            "variance typedef",
            "nested rec typedef",
            "symmetric ref union eq",
            "poly opt HOF / fn select",
            "param abstract Cast/Eq/Ord",
            "cross-module select",
            "2-hop alias trait target",
            "constructor labeled trait",
            "dynamic sig opaque/forward typedef",
            "fold direct self-call",
            "fold bottom init",
            "bool Error ?/$",
            "nested partial struct",
            "shadowed dynamic HOF",
        ];
        for (name, c) in names.iter().zip(counts) {
            assert!(c * 100 >= N, "{name}: only {c}/{N} programs (<1%)");
        }
    }
}
