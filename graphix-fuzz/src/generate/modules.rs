//! Module emission: a generated module is a pair of wrapper file
//! sections (`m{i}.gx` + usually `m{i}.gxi`) plus registrations into
//! the main scope, where public lambdas enter the callable vocabulary
//! under their absolute path (`m0::f1`). The module's own scope is
//! self-contained: a root-mounted module cannot see main bindings.

use super::{
    GenCfg, GenCtx, GenStats, chance, exprs,
    types::{self, GenType, I64, NumTy},
};
use crate::mutate::Rng;
use compact_str::format_compact;

pub(super) struct GenModule {
    /// Wrapper file sections: `m{i}.gx` and, unless the bare-module
    /// variant fired, `m{i}.gxi`.
    pub files: Vec<(String, String)>,
    /// Statements for the main body.
    pub stmts: Vec<String>,
}

/// A sibling module's public (`m<j>::…`) does not resolve bare inside a
/// later module. One road is drawn per module: 0 keeps the plain
/// spelling and emits a `use super::{m0, …};` header, 1 rewrites
/// references to `super::m<j>::…` inline, 2 to `package::m<j>::…`.
fn sibling_qualified(n: &str) -> bool {
    n.strip_prefix('m').and_then(|r| r.split_once("::")).is_some_and(|(digits, _)| {
        !digits.is_empty() && digits.bytes().all(|b| b.is_ascii_digit())
    })
}

/// Walk the abstract-type module fields nested in a vocabulary entry's
/// type. Roads 1/2 prefix them; registration back into main strips the
/// prefix so the main vocabulary stays plain.
fn map_abstract(t: &mut GenType, f: &impl Fn(&mut String)) {
    match t {
        GenType::Abstract { module, .. } => f(module),
        GenType::Tuple(ts) => ts.iter_mut().for_each(|t| map_abstract(t, f)),
        GenType::Array(t)
        | GenType::List(t)
        | GenType::Map { val: t, .. }
        | GenType::Nullable(t)
        | GenType::Ref { inner: t, .. } => map_abstract(t, f),
        GenType::Struct(fs) => fs.iter_mut().for_each(|(_, t)| map_abstract(t, f)),
        GenType::Union(ms) => ms.iter_mut().for_each(|t| map_abstract(t, f)),
        GenType::Variant(vs) => vs
            .iter_mut()
            .for_each(|(_, ts)| ts.iter_mut().for_each(|t| map_abstract(t, f))),
        GenType::Fn { params, ret, .. } => {
            params.iter_mut().for_each(|t| map_abstract(t, f));
            map_abstract(ret, f)
        }
        GenType::Num(_)
        | GenType::Bool
        | GenType::Str
        | GenType::Dur
        | GenType::Time
        | GenType::Bytes => (),
    }
}

/// Bind a read of the imported `name` in the main scope: a call when it
/// is a function, else its value.
fn read_import(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    name: &str,
    ty: &GenType,
    stmts: &mut Vec<String>,
) {
    let (read, rty) = match ty {
        GenType::Fn { labels, params, ret } => {
            (format!("{name}({})", exprs::call_args(ctx, rng, labels, params, 1)), &**ret)
        }
        t => (name.to_string(), t),
    };
    let v = ctx.fresh();
    stmts.push(format!("let {v} = {read}"));
    ctx.push(v, rty.clone());
}

/// Emit one module. Public lambdas are registered in `ctx` under
/// `m{idx}::name`; an abstract-type round-trip (when present) binds an
/// i64 in the main scope via `stmts`.
pub(super) fn gen_module(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    cfg: &GenCfg,
    stats: &mut GenStats,
    idx: usize,
) -> GenModule {
    stats.module = true;
    let mname = format!("m{idx}");
    // The module's own scope: params, locals, and earlier modules'
    // path-qualified publics (`mod m0;` is declared before `mod m1;`).
    // Main-body bindings are dropped; names still come from the shared
    // collision pool.
    let mut inner = ctx.clone();
    inner.vars.retain(|(n, _)| n.contains("::"));
    // decided up front: unannotated-return impls are legal only when the
    // interface states the full type
    let has_gxi = !chance(rng, cfg.p_bare_module);
    let mut gx = String::new();
    let mut gxi = String::new();
    // The cross-module road (see `sibling_qualified`). Road 0's `use`
    // header goes into the gxi when present: its imports apply to the impl.
    let road = if idx > 0 { rng.below(3) } else { 0 };
    if road != 0 {
        let prefix = if road == 1 { "super" } else { "package" };
        for (n, t) in inner.vars.iter_mut() {
            if sibling_qualified(n) {
                *n = format!("{prefix}::{n}");
            }
            if let super::Entry::Val(t) = t {
                map_abstract(t, &|module| {
                    if !module.contains("::") {
                        *module = format!("{prefix}::{module}");
                    }
                });
            }
        }
        stats.use_vocab = true;
    }
    let mut public: Vec<(String, GenType)> = Vec::new();
    // optional exported constant, emitted first so later fn bodies can
    // reference it
    let konst = if chance(rng, 0.5) {
        let k = format!("k{idx}");
        let kty = if chance(rng, 0.3) {
            types::random_type(rng, 1)
        } else {
            types::scalar_type(rng)
        };
        let kv = exprs::gen_typed(&inner, rng, &kty, 1);
        gx.push_str(&format!("let {k}: {t} = {kv};\n", t = kty.render()));
        gxi.push_str(&format!("val {k}: {};\n", kty.render()));
        inner.push(k.clone(), kty.clone());
        ctx.push(format!("{mname}::{k}"), kty.clone());
        stats.iface_const = true;
        Some((k, kty))
    } else {
        None
    };
    // optional private helper, used by the first public lambda and
    // absent from the interface
    let helper = if chance(rng, 0.5) {
        let h = format!("h{idx}");
        let ht = types::numeric_type(rng);
        let p = inner.fresh();
        let body = {
            let m = inner.mark();
            inner.push(p.clone(), ht.clone());
            let b = exprs::gen_typed(&inner, rng, &ht, 2);
            inner.truncate(m);
            b
        };
        gx.push_str(&format!("let {h} = |{p}: {t}| -> {t} {body};\n", t = ht.render()));
        Some((h, ht))
    } else {
        None
    };
    // An interface-boundary type: scalars keep the majority; composites
    // and the occasional tag union cross too.
    let iface_type = |rng: &mut Rng, stats: &mut GenStats| match rng.below(10) {
        0..=4 => types::scalar_type(rng),
        5..=8 => {
            let t = types::random_type(rng, 2);
            if !t.is_scalar() {
                stats.composite_iface = true;
            }
            t
        }
        _ => {
            stats.composite_iface = true;
            types::random_variant(rng, 1)
        }
    };
    // cross-module wiring (later modules): pick an earlier module's
    // public fn, pin f0's return type to the callee's, splice the call
    // into f0's body
    let cross = if idx > 0 && chance(rng, 0.6) {
        let cands: Vec<(String, Vec<GenType>, GenType)> = inner
            .visible_values()
            .into_iter()
            .filter(|(n, _)| n.contains("::"))
            .filter_map(|(n, t)| match t {
                GenType::Fn { params, ret, .. } => {
                    Some((n.to_string(), params.clone(), (**ret).clone()))
                }
                _ => None,
            })
            .collect();
        (!cands.is_empty()).then(|| cands[rng.below(cands.len())].clone())
    } else {
        None
    };
    let nfns = 1 + rng.below(3);
    for i in 0..nfns {
        let fname = format!("f{i}");
        let arity = 1 + rng.below(2);
        // params only, never returns: `&T` across the interface
        let params: Vec<GenType> = (0..arity)
            .map(|_| {
                if chance(rng, 0.15) {
                    stats.ref_op = true;
                    GenType::Ref {
                        inner: Box::new(types::scalar_type(rng)),
                        mutable: false,
                    }
                } else {
                    iface_type(rng, stats)
                }
            })
            .collect();
        let ret = match (i, &cross) {
            (0, Some((_, _, rty))) => rty.clone(),
            _ => iface_type(rng, stats),
        };
        let names: Vec<String> = (0..arity).map(|_| inner.fresh()).collect();
        let m = inner.mark();
        for (n, t) in names.iter().zip(params.iter()) {
            inner.push(n.clone(), t.clone());
        }
        let mut body = exprs::gen_typed(&inner, rng, &ret, 2);
        if i == 0
            && let Some((callee, ptys, _)) = &cross
        {
            let args: Vec<String> =
                ptys.iter().map(|t| exprs::gen_typed(&inner, rng, t, 1)).collect();
            let call = format!("{callee}({})", args.join(", "));
            // merge with the organic body where `+` is defined
            body = if ret.is_numeric() { format!("({call} + ({body}))") } else { call };
        }
        if i == 0
            && let Some((h, ht)) = &helper
            && *ht == ret
        {
            let arg = exprs::gen_typed(&inner, rng, ht, 1);
            body = format!("{h}({arg}) + ({body})");
        }
        inner.truncate(m);
        let sig: Vec<String> = names
            .iter()
            .zip(params.iter())
            .map(|(n, t)| format!("{n}: {}", t.render()))
            .collect();
        // Unannotated return: the impl's return type is inferred and
        // checked against the interface. Only where inference reproduces
        // the type exactly: the signature must match, it never narrows.
        if has_gxi && ret.infers_exact() && chance(rng, 0.3) {
            stats.unannotated_ret = true;
            gx.push_str(&format!("let {fname} = |{}| {body};\n", sig.join(", ")));
        } else {
            gx.push_str(&format!(
                "let {fname} = |{}| -> {} {body};\n",
                sig.join(", "),
                ret.render()
            ));
        }
        let fty = GenType::func(params.clone(), ret.clone());
        if chance(rng, 0.15) {
            gxi.push_str("/// generated\n");
        }
        gxi.push_str(&format!("val {fname}: {};\n", fty.render()));
        inner.push(fname.clone(), fty.clone());
        public.push((fname, fty));
    }
    // Select inside the module (for `Solving::absorb` select-ID shifting
    // across sibling interface modules) and, for later modules, a deferred
    // select plus a cross-module select over an earlier sibling's public fn.
    if idx == 0 && chance(rng, 0.7) {
        let msel_body = "let msel = |x: i64| -> i64 select (x % i64:2) { i64:0 => x + i64:1, _ => x * i64:2 };\n";
        gx.push_str(msel_body);
        gxi.push_str("val msel: fn(x: i64) -> i64;\n");
        let fty = GenType::func(vec![I64], I64);
        inner.push("msel".into(), fty.clone());
        public.push(("msel".into(), fty));
    } else if idx > 0 && chance(rng, 0.85) {
        stats.cross_module_select = true;
        let deferred = if !ctx.codecs {
            "let dsel = |k: i64| -> i64 { \
               let a = never(); \
               let b = select (a, i64:0) { (`Wrap(v), _) => v, _ => `Foo(i64:1) }; \
               let y = select b { `Foo(n) => n + k }; \
               a <- select (k % i64:2) { i64:0 => `Wrap(`Foo(i64:3)), _ => `Other }; \
               y \
             };\n"
        } else {
            "let dsel = |k: i64| -> i64 { \
               let route = |x| select (x, i64:0) { (`Wrap(`Foo(n)), _) => n + k, _ => k }; \
               route(select (k % i64:2) { i64:0 => `Wrap(`Foo(i64:3)), _ => `Other }) \
             };\n"
        };
        gx.push_str(deferred);
        gxi.push_str("val dsel: fn(k: i64) -> i64;\n");
        let dty = GenType::func(vec![I64], I64);
        inner.push("dsel".into(), dty.clone());
        public.push(("dsel".into(), dty));
        if let Some((callee, ptys, rty)) = &cross {
            let args: Vec<String> =
                ptys.iter().map(|t| exprs::gen_typed(&inner, rng, t, 1)).collect();
            let call = format!("{callee}({})", args.join(", "));
            let xbody = match rty {
                GenType::Num(NumTy::I64) => {
                    format!("select ({call}) {{ i64:0 => k + i64:1, v => v + k }}")
                }
                GenType::Bool => {
                    format!("select ({call}) {{ true => k + i64:1, false => k }}")
                }
                _ => format!(
                    "select ({call}, k) {{ (_, n) if n > i64:0 => n + i64:1, (_, n) => n }}"
                ),
            };
            gx.push_str(&format!("let xsel = |k: i64| -> i64 {xbody};\n"));
            gxi.push_str("val xsel: fn(k: i64) -> i64;\n");
            let xty = GenType::func(vec![I64], I64);
            inner.push("xsel".into(), xty.clone());
            public.push(("xsel".into(), xty));
        }
    }
    // Optional abstract type: `type T;` in the interface, a hidden
    // concrete def in the impl, constructor + accessor registered as main
    // vocabulary over `GenType::Abstract`, so T values flow first-class.
    // In the bare-module variant `m<i>::T` is a public newtype.
    let mut stmts = if chance(rng, cfg.p_abstract) {
        gen_abstract_section(ctx, rng, stats, &mname, has_gxi, &mut gx, &mut gxi)
    } else {
        Vec::new()
    };
    if idx > 0 && public.iter().any(|(n, _)| n == "dsel") {
        let arg = exprs::gen_typed(ctx, rng, &I64, 1);
        let v = ctx.fresh();
        stmts.push(format!("let {v} = {mname}::dsel({arg})"));
        ctx.push(v, I64);
    }
    if idx > 0 && public.iter().any(|(n, _)| n == "xsel") {
        let arg = exprs::gen_typed(ctx, rng, &I64, 1);
        let v = ctx.fresh();
        stmts.push(format!("let {v} = {mname}::xsel({arg})"));
        ctx.push(v, I64);
    }
    // Register the public lambdas in main under their absolute paths,
    // road prefixes stripped.
    let plain = |fty: &GenType| {
        let mut fty = fty.clone();
        map_abstract(&mut fty, &|module| {
            for p in ["super::", "package::"] {
                if let Some(r) = module.strip_prefix(p) {
                    *module = r.to_string();
                }
            }
        });
        fty
    };
    for (fname, fty) in &public {
        ctx.push(format!("{mname}::{fname}"), plain(fty));
    }
    // main-scope import vocabulary: a plain item import, a rename (`f0`
    // collides across modules), and for the first module a glob
    if chance(rng, 0.4) {
        stats.use_vocab = true;
        match rng.below(3) {
            0 if konst.is_some() => {
                let (k, kty) = konst.clone().unwrap();
                stmts.push(format!("use {mname}::{k}"));
                read_import(ctx, rng, &k, &kty, &mut stmts);
                ctx.push_foreign(k, kty);
            }
            1 if idx == 0 => {
                stmts.push(format!("use {mname}::*"));
                for (fname, fty) in &public {
                    ctx.push_foreign(fname.clone(), plain(fty));
                }
                if let Some((k, kty)) = &konst {
                    ctx.push_foreign(k.clone(), kty.clone());
                }
                let (fname, fty) = &public[rng.below(public.len())];
                read_import(ctx, rng, fname, &plain(fty), &mut stmts);
            }
            _ => {
                let (fname, fty) = &public[rng.below(public.len())];
                let alias = ctx.fresh();
                stmts.push(format!("use {mname}::{fname} as {alias}"));
                read_import(ctx, rng, &alias, &plain(fty), &mut stmts);
                ctx.push_foreign(alias, plain(fty));
            }
        }
    }
    // a trailing expression statement
    if chance(rng, 0.15) {
        let t = types::scalar_type(rng);
        let e = exprs::gen_typed(&inner, rng, &t, 1);
        gx.push_str(&format!("{e}\n"));
    }
    // textual, but exact: `m<j>::` for an earlier j can only appear
    // through a vocabulary reference
    let reads = |text: &str, j: usize| text.contains(&format!("m{j}::"));
    if (0..idx).any(|j| reads(&gx, j)) {
        stats.cross_module_call = true;
    }
    // road 0's header names the earlier modules the module reads
    let header: Vec<String> = match road {
        0 => (0..idx)
            .filter(|&j| reads(&gx, j) || (has_gxi && reads(&gxi, j)))
            .map(|j| format!("m{j}"))
            .collect(),
        _ => Vec::new(),
    };
    if !header.is_empty() {
        let header = format!("use super::{{{}}};\n", header.join(", "));
        match has_gxi {
            true => gxi.insert_str(0, &header),
            false => gx.insert_str(0, &header),
        }
        stats.use_vocab = true;
    }
    let mut files = vec![(format!("{mname}.gx"), gx.trim_end().to_string())];
    if has_gxi {
        files.insert(0, (format!("{mname}.gxi"), gxi.trim_end().to_string()));
    }
    GenModule { files, stmts }
}

/// Emit a dynamic module: a raw-string-literal source compiled at
/// runtime against a declared sig, consumed through the status gate.
/// Every outcome (load, sig mismatch, a reach past the sig's imports,
/// syntax error) is deterministic at Exact strength, so
/// negative variants exercise the error arm as first-class outcomes.
pub(super) fn gen_dynamic_module(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    _cfg: &GenCfg,
    stats: &mut GenStats,
    idx: usize,
) -> Vec<String> {
    stats.dynamic_module = true;
    let dname = format!("d{idx}");
    let mut inner = ctx.clone();
    inner.truncate(0);
    inner.codecs = false;
    let mut extra_imports = String::new();
    // optional outer i64 binding granted via `use super::`
    let outer_grant = if chance(rng, 0.35) {
        let mut seen = Vec::new();
        let mut found = None;
        for (n, e) in ctx.vars.iter().rev() {
            if n.contains("::") || seen.contains(n) {
                continue;
            }
            seen.push(n.clone());
            if matches!(e, super::Entry::Val(t) if *t == I64) {
                found = Some(n.clone());
                break;
            }
        }
        found
    } else {
        None
    };
    if let Some(ref g) = outer_grant {
        extra_imports.push_str(&format!("use super::{g}; "));
        inner.push_foreign(g.clone(), I64);
    }
    let single_name_grant = chance(rng, 0.25);
    let mut src = String::new();
    let use_private_abstract = !single_name_grant && chance(rng, 0.3);
    let use_sig_typedef =
        !single_name_grant && !use_private_abstract && chance(rng, 0.55);
    let mut sig = String::new();
    let sig_td_rec = use_sig_typedef && chance(rng, 0.5);
    if use_private_abstract {
        src.push_str(
            "type PrivC = Abstract<i64>;\n\
             impl Eq for PrivC { let eq = |a, b| a.0 == b.0 };\n\
             impl Display for PrivC { let fmt = |c| \"C<[c.0]>\" };\n",
        );
    } else if use_sig_typedef {
        stats.dyn_sig_typedef = true;
        if sig_td_rec {
            sig.push_str(
                "type Tree = [`Leaf(i64), `Step(Wrap<Tree>)]; \
                 type Wrap<'a>; \
                 val wrap: fn(x: i64) -> Tree; \
                 val depth: fn(t: Tree) -> i64; ",
            );
            src.push_str(
                "type Wrap<'a> = Abstract<'a>;\n\
                 let wrap = |x: i64| -> Tree `Step(Wrap(`Leaf(x)));\n\
                 let depth = |t: Tree| -> i64 select t { \
                   `Leaf(k) => k, \
                   `Step(w) => select w.0 { `Leaf(k) => k + i64:1, _ => i64:0 } \
                 };\n",
            );
        } else {
            sig.push_str(
                "type Pair = (Item, i64); \
                 type Item = [`Tag(Opaq), `Num(i64)]; \
                 type Opaq; \
                 impl Eq for Opaq; \
                 val mk_p: fn(x: i64) -> Pair; \
                 val un_p: fn(p: Pair) -> i64; ",
            );
            src.push_str(
                "type Opaq = Abstract<i64>;\n\
                 impl Eq for Opaq { let eq = |a, b| a.0 == b.0 };\n\
                 let mk_p = |x: i64| -> Pair (`Tag(Opaq(x)), x + i64:1);\n\
                 let un_p = |p: Pair| -> i64 select p.0 { \
                   `Tag(o) => select o == Opaq(p.1) { true => o.0, false => o.0 + p.1 }, \
                   `Num(k) => k + p.1 \
                 };\n",
            );
        }
    }
    // optional hidden binding, used through capture, never in the sig
    if chance(rng, 0.4) {
        let h = inner.fresh();
        let v = if single_name_grant {
            format!("len([i64:1, i64:{}])", 2 + rng.below(5))
        } else {
            exprs::gen_typed(&inner, rng, &I64, 1)
        };
        src.push_str(&format!("let {h} = {v};\n"));
        inner.push(h, I64);
    }
    let nfns = 1 + rng.below(2);
    let mut public: Vec<(String, GenType)> = Vec::new();
    for i in 0..nfns {
        let fname = format!("g{i}");
        let arity = 1 + rng.below(2);
        let params: Vec<GenType> = if single_name_grant {
            vec![I64; arity]
        } else {
            (0..arity).map(|_| types::scalar_type(rng)).collect()
        };
        let ret = if single_name_grant || (use_private_abstract && i == 0) {
            I64
        } else {
            types::scalar_type(rng)
        };
        let names: Vec<String> = (0..arity).map(|_| inner.fresh()).collect();
        let m = inner.mark();
        for (n, t) in names.iter().zip(params.iter()) {
            inner.push(n.clone(), t.clone());
        }
        let body = if single_name_grant {
            let p0 = &names[0];
            if let Some(ref g) = outer_grant {
                format!("len([{p0}, {g}]) + {p0}")
            } else {
                format!("len([{p0}, i64:1]) + {p0}")
            }
        } else if use_private_abstract && i == 0 {
            let p0 = &names[0];
            let base = if params[0] == I64 { p0.as_str() } else { "i64:3" };
            format!(
                "select PrivC({base}) == PrivC({base} + i64:1) {{ \
                 true => i64:0, false => str::len(\"[PrivC({base})]\") }}"
            )
        } else {
            exprs::gen_typed(&inner, rng, &ret, 2)
        };
        inner.truncate(m);
        let sigp: Vec<String> = names
            .iter()
            .zip(params.iter())
            .map(|(n, t)| format!("{n}: {}", t.render()))
            .collect();
        src.push_str(&format!(
            "let {fname} = |{}| -> {} {body};\n",
            sigp.join(", "),
            ret.render()
        ));
        let fty = GenType::func(params, ret);
        sig.push_str(&format!("val {fname}: {}; ", fty.render()));
        public.push((fname, fty));
    }
    // negative variants: syntax error, missing val, or core-only grant
    let syntax_err = chance(rng, 0.08);
    let sig_mismatch = !syntax_err && chance(rng, 0.12);
    if sig_mismatch {
        sig.push_str("val absent: fn(x: i64) -> i64; ");
    }
    let core_only = !single_name_grant
        && !use_private_abstract
        && !use_sig_typedef
        && chance(rng, 0.2);
    let base_imports = if single_name_grant {
        "use core; use array::len;"
    } else if core_only {
        "use core;"
    } else {
        super::BODY_PACKAGES
    };
    let imports = format!("{base_imports} {extra_imports}");
    let body_src = if syntax_err {
        "let g0 = |x: i64| (x +".to_string()
    } else {
        src.trim_end().trim_end_matches(';').to_string()
    };
    let src = super::raw_string(&body_src);
    let status = ctx.fresh();
    let sig = sig.trim_end().trim_end_matches(';');
    let mut stmts =
        vec![super::dynamic_module(&status, &dname, imports.trim(), sig, &src)];
    // consume one public fn through the status gate
    let (fname, fty) = &public[rng.below(public.len())];
    let GenType::Fn { params, ret, .. } = fty else { unreachable!() };
    let args: Vec<String> =
        params.iter().map(|t| exprs::gen_typed(ctx, rng, t, 1)).collect();
    let fallback = exprs::gen_typed(ctx, rng, ret, 1);
    let v = ctx.fresh();
    let call = format!("{dname}::{fname}({})", args.join(", "));
    stmts.push(super::dynamic_module_use(&v, &status, &fallback, &call));
    ctx.push(v, (**ret).clone());
    if use_sig_typedef {
        let arg = exprs::gen_typed(ctx, rng, &I64, 1);
        let vp = ctx.fresh();
        let td_call = if sig_td_rec {
            format!("{dname}::depth({dname}::wrap({arg}))")
        } else {
            format!("{dname}::un_p({dname}::mk_p({arg}))")
        };
        stmts.push(super::dynamic_module_use(&vp, &status, "i64:0", &td_call));
        ctx.push(vp, I64);
    }
    if !syntax_err && !sig_mismatch && !core_only {
        for (fname, fty) in public {
            let alias = ctx.fresh();
            stmts.push(format!("let {alias} = {dname}::{fname}"));
            ctx.push_foreign(alias, fty);
        }
    }
    stmts
}

/// Optional abstract type `T` (plus optional traits, core traits,
/// `Collection`-generic helper and parameterized `B<'a>`) appended to a
/// generated module's `.gx`/`.gxi` sources, returning the seeded main-scope
/// statements.
fn gen_abstract_section(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    stats: &mut GenStats,
    mname: &str,
    has_gxi: bool,
    gx: &mut String,
    gxi: &mut String,
) -> Vec<String> {
    let mut stmts = Vec::new();
    let reg = |ctx: &mut GenCtx, name: &str, params: Vec<GenType>, ret: GenType| {
        ctx.push(format!("{mname}::{name}"), GenType::func(params, ret));
    };
    let concrete = match rng.below(3) {
        0 => I64,
        1 => GenType::Tuple(vec![I64, I64]),
        _ => GenType::Array(Box::new(I64)),
    };
    let (mk_body, un_body) = match &concrete {
        GenType::Num(NumTy::I64) => ("T(x)".to_string(), "t.0".to_string()),
        GenType::Tuple(_) => {
            ("T((x, x + i64:1))".to_string(), "{ let T((a, _)) = t; a }".to_string())
        }
        _ => ("T([x, x])".to_string(), "t.0[0]$".to_string()),
    };
    gxi.push_str("type T;\nval mk: fn(x: i64) -> T;\nval un: fn(t: T) -> i64;\n");
    gx.push_str(&format!(
        "type T = Abstract<{}>;\nlet mk = |x: i64| -> T {mk_body};\nlet un = |t: T| -> i64 {un_body};\n",
        concrete.render()
    ));
    let aty = GenType::Abstract { module: mname.to_string(), boxed: false };
    let has_tr = chance(rng, 0.6);
    if has_tr {
        let override_default = chance(rng, 0.5);
        let decl = "trait Tr { val tv: fn(self) -> i64; val tw: fn(self) -> i64 = |s| tv(s) + i64:1 };\n";
        let tw = if override_default {
            format!("; let tw = |t| {un_body} * i64:2")
        } else {
            String::new()
        };
        let imp = format!("impl Tr for T {{ let tv = |t| {un_body}{tw} }};\n");
        let via = "'a: Tr |x: 'a| Tr::tw(x);\n";
        if has_gxi {
            gxi.push_str(decl);
            gxi.push_str("impl Tr for T;\nval via: fn<'a: Tr>(x: 'a) -> i64;\n");
            gx.push_str(&imp);
            gx.push_str(&format!("let via = {via}"));
        } else {
            gx.push_str(decl);
            gx.push_str(&format!("let via = {via}"));
            gx.push_str(&imp);
        }
        reg(ctx, "Tr::tv", vec![aty.clone()], I64);
        reg(ctx, "via", vec![aty.clone()], I64);
        stats.trait_call = true;
        if chance(rng, 0.5) {
            let decl = "type T2;\nval mk2: fn(x: i64) -> T2;\nimpl Tr for T2;\nval both: fn(v: [T, T2]) -> i64;\n";
            let body = "type T2 = Abstract<i64>;\nlet mk2 = |x: i64| -> T2 T2(x);\nimpl Tr for T2 { let tv = |t| t.0 };\nlet both = |v: [T, T2]| -> i64 Tr::tv(v);\n";
            if has_gxi {
                gxi.push_str(decl);
            }
            gx.push_str(body);
            reg(ctx, "both", vec![aty.clone()], I64);
            let arg = exprs::gen_typed(ctx, rng, &I64, 1);
            let w = ctx.fresh();
            stmts.push(format!("let {w} = {mname}::both({mname}::mk2({arg}))"));
            ctx.push(w, I64);
            stats.trait_union = true;
        }
        if chance(rng, 0.5) {
            let decl = "val tsum: fn<'a: Tr>(xs: Array<'a>) -> i64;\n";
            let body = "let tsum = 'a: Tr |xs: Array<'a>| -> i64 array::fold(xs, i64:0, |acc, x| acc + Tr::tv(x));\n";
            if has_gxi {
                gxi.push_str(decl);
            }
            gx.push_str(body);
            reg(ctx, "tsum", vec![GenType::Array(Box::new(aty.clone()))], I64);
            stats.bounded_hof = true;
        }
        if chance(rng, 0.5) {
            if has_gxi {
                gxi.push_str(
                    "impl Tr for i64;\nimpl<'a: Tr> Tr for Array<'a>;\n\
                     val vi: fn(x: i64) -> i64;\nval va: fn(x: Array<i64>) -> i64;\n\
                     val vaa: fn(x: Array<Array<i64>>) -> i64;\n",
                );
            }
            gx.push_str(
                "impl Tr for i64 { let tv = |x| x * i64:2 };\n\
                 impl<'a: Tr> Tr for Array<'a> { let tv = |xs| \
                 array::fold(xs, i64:0, |acc, x| acc + Tr::tv(x)) };\n\
                 let vi = |x: i64| -> i64 via(x);\n\
                 let va = |x: Array<i64>| -> i64 via(x);\n\
                 let vaa = |x: Array<Array<i64>>| -> i64 via(x);\n",
            );
            let arr = |t: GenType| GenType::Array(Box::new(t));
            for (f, p) in [("vi", I64), ("va", arr(I64)), ("vaa", arr(arr(I64)))] {
                reg(ctx, f, vec![p], I64);
            }
            let (a, b) = (
                exprs::gen_typed(ctx, rng, &I64, 1),
                exprs::gen_typed(ctx, rng, &I64, 1),
            );
            let w = ctx.fresh();
            stmts.push(format!("let {w} = {mname}::vaa([[{a}], [{b}, {a}]])"));
            ctx.push(w, I64);
            stats.generic_impl = true;
        }
    }
    if chance(rng, 0.5) {
        let decls = "impl Eq for T;\nimpl Ord for T;\nimpl Display for T;\nval teq: fn(a: T, b: T) -> bool;\nval teqa: fn(a: T, b: T) -> bool;\nval tshow: fn(t: T) -> string;\nval tmap: fn(a: T, b: T) -> i64;\n";
        let impls = "impl Eq for T { let eq = |a, b| un(a) % i64:2 == un(b) % i64:2 };\nimpl Ord for T { let cmp = |a, b| select (un(a) % i64:2, un(b) % i64:2) { (x, y) if x < y => `Less, (x, y) if x > y => `Greater, _ => `Equal } };\nimpl Display for T { let fmt = |t| \"T<[un(t)]>\" };\n";
        let fns = "let teq = |a: T, b: T| -> bool a == b && (a <= b || a > b);\nlet teqa = |a: T, b: T| -> bool [a, a] == [b, a];\nlet tshow = |t: T| -> string \"[t]|[(t, i64:1)]\";\nlet tmap = |a: T, b: T| -> i64 { let m = {a => i64:1, b => i64:2}; map::len(m) + map::len(map::insert(m, a, i64:3)) };\n";
        if has_gxi {
            gxi.push_str(decls);
        }
        gx.push_str(impls);
        gx.push_str(fns);
        reg(ctx, "teq", vec![aty.clone(), aty.clone()], GenType::Bool);
        reg(ctx, "teqa", vec![aty.clone(), aty.clone()], GenType::Bool);
        reg(ctx, "tmap", vec![aty.clone(), aty.clone()], I64);
        reg(ctx, "tshow", vec![aty.clone()], GenType::Str);
        stats.core_trait = true;
    }
    if chance(rng, 0.5) {
        let decl = "val csize: fn(c: Collection) -> i64;\n";
        let body = "let csize = |c: Collection| Collection::fold(c, i64:0, |acc, x| acc + i64:1);\n";
        if has_gxi {
            gxi.push_str(decl);
        }
        gx.push_str(body);
        for pty in [
            GenType::Array(Box::new(I64)),
            types::str_map(I64),
            GenType::Array(Box::new(GenType::Str)),
        ] {
            reg(ctx, "csize", vec![pty], I64);
        }
        stats.collection_generic = true;
    }
    reg(ctx, "mk", vec![I64], aty.clone());
    reg(ctx, "un", vec![aty.clone()], I64);
    if chance(rng, 0.7) {
        if has_gxi {
            gxi.push_str(
                "type B<'a>;\nval mkb: fn(x: 'a) -> B<'a>;\nval unb: fn(b: B<'a>) -> 'a;\n",
            );
        }
        gx.push_str(
            "type B<'a> = Abstract<'a>;\nlet mkb = |x| B(x);\nlet unb = |b: B<'a>| b.0;\n",
        );
        let bty = GenType::Abstract { module: mname.to_string(), boxed: true };
        reg(ctx, "mkb", vec![I64], bty.clone());
        reg(ctx, "unb", vec![bty.clone()], I64);
        if chance(rng, 0.75) {
            stats.param_abstract_cast = true;
            let generic_cast = chance(rng, 0.5);
            if has_gxi {
                if generic_cast {
                    gxi.push_str("impl<'a> Cast for B<'a>;\n");
                } else {
                    gxi.push_str("impl Cast for B<i64>;\nimpl Cast for B<string>;\n");
                }
                gxi.push_str(
                    "impl Eq for B<i64>;\nimpl Ord for B<i64>;\n\
                     val bmap: fn(a: B<i64>, b: B<i64>) -> i64;\n\
                     val bcast: fn(x: B<i64>) -> i64;\n",
                );
            }
            if generic_cast {
                gx.push_str("impl<'a> Cast for B<'a> {};\n");
            } else {
                gx.push_str(
                    "impl Cast for B<i64> { let to_value = |b: B<i64>| b.0 + i64:10 };\n\
                     impl Cast for B<string> {};\n",
                );
            }
            gx.push_str(
                "impl Eq for B<i64> { let eq = |a, b| a.0 == b.0 };\n\
                 impl Ord for B<i64> { let cmp = |a, b| select a.0 > b.0 { \
                   true => `Less, \
                   false => select a.0 == b.0 { true => `Equal, false => `Greater } \
                 } };\n\
                 let bmap = |a: B<i64>, b: B<i64>| -> i64 { \
                   let m: Map<B<i64>, i64> = {a => i64:1, b => i64:2}; \
                   let m2 = map::map(m, |v| v + i64:1); \
                   map::fold(m2, i64:0, |acc, v| acc + v) \
                     + map::fold_kv(m2, i64:0, |acc, k, v| acc + unb(k) + v) \
                 };\n\
                 let bcast = |x: B<i64>| -> i64 { \
                   let a: Any = x; \
                   unb(cast<B<i64>>(a)$) + str::len(unb(cast<B<string>>(a)$)) \
                 };\n",
            );
            reg(ctx, "bmap", vec![bty.clone(), bty.clone()], I64);
            reg(ctx, "bcast", vec![bty.clone()], I64);
            let a1 = exprs::gen_typed(ctx, rng, &I64, 1);
            let a2 = exprs::gen_typed(ctx, rng, &I64, 1);
            let (vm, vc) = (ctx.fresh(), ctx.fresh());
            stmts.push(format!(
                "let {vm} = {mname}::bmap({mname}::mkb({a1}), {mname}::mkb({a2}))"
            ));
            stmts.push(format!("let {vc} = {mname}::bcast({mname}::mkb({a1}))"));
            ctx.push(vm, I64);
            ctx.push(vc, I64);
        }
        let arg = exprs::gen_typed(ctx, rng, &I64, 1);
        let v = ctx.fresh();
        stmts.push(format!("let {v} = {mname}::mkb({arg})"));
        ctx.push(v, bty);
        stats.abstract_param = true;
    }
    if chance(rng, 0.55) {
        stats.alias_trait_target = true;
        let tr_gxi = if has_tr { "impl Tr for H2;\n" } else { "" };
        let tr_gx =
            if has_tr { "impl Tr for H2 { let tv = |t| t.0 + i64:3 };\n" } else { "" };
        let tr_call = if has_tr { " + Tr::tv(H0(x))" } else { "" };
        if has_gxi {
            gxi.push_str(&format!(
                "type H0;\ntype H1 = H0;\ntype H2 = H1;\n\
                 impl Cast for H2;\nimpl Eq for H2;\n{tr_gxi}\
                 val htest: fn(x: i64, y: i64) -> i64;\n"
            ));
        }
        let alias_defs = if has_gxi { "" } else { "type H1 = H0;\ntype H2 = H1;\n" };
        gx.push_str(&format!(
            "type H0 = Abstract<i64>;\n{alias_defs}\
             impl Cast for H2 {{}};\n\
             impl Eq for H2 {{ let eq = |a, b| a.0 % i64:10 == b.0 % i64:10 }};\n\
             {tr_gx}\
             let htest = |x: i64, y: i64| -> i64 \
               cast<i64>(H0(x))$ + select H0(x) == H0(y) {{ true => i64:1, false => i64:0 }}{tr_call};\n"
        ));
        reg(ctx, "htest", vec![I64, I64], I64);
        let (a1, a2) =
            (exprs::gen_typed(ctx, rng, &I64, 1), exprs::gen_typed(ctx, rng, &I64, 1));
        let vh = ctx.fresh();
        stmts.push(format!("let {vh} = {mname}::htest({a1}, {a2})"));
        ctx.push(vh, I64);
    }
    if chance(rng, 0.5) {
        stats.ctor_labeled_trait = true;
        let by = 1 + rng.below(7);
        let sc = 1 + rng.below(4);
        let ctr_decl = "trait CTr { val shift: fn(?#by: i64, ?#scale: i64, self<'a>, extra: i64) -> i64 };\n";
        let ctr_impls = "impl CTr for Array<'_> { let shift = |#by = i64:10, #scale = i64:2, xs, extra| array::len(xs) * scale + by + extra };\n\
                         impl CTr for List<'_> { let shift = |#by = i64:5, #scale = i64:3, xs, extra| list::len(xs) * scale + by + extra };\n";
        let ctest_body = format_compact!(
            "let ctest = |x: i64| -> i64 \
               CTr::shift([x, i64:1], i64:3) \
               + CTr::shift(#by: i64:{by}, [x], i64:2) \
               + CTr::shift(#scale: i64:{sc}, #by: i64:{by}, [<x, i64:5>], i64:1);\n"
        );
        if has_gxi {
            gxi.push_str(ctr_decl);
            gxi.push_str(
                "impl CTr for Array<'_>;\nimpl CTr for List<'_>;\n\
                 val ctest: fn(x: i64) -> i64;\n",
            );
            gx.push_str(ctr_impls);
            gx.push_str(&ctest_body);
        } else {
            gx.push_str(ctr_decl);
            gx.push_str(ctr_impls);
            gx.push_str(&ctest_body);
        }
        reg(ctx, "ctest", vec![I64], I64);
        let a1 = exprs::gen_typed(ctx, rng, &I64, 1);
        let vc = ctx.fresh();
        stmts.push(format!("let {vc} = {mname}::ctest({a1})"));
        ctx.push(vc, I64);
    }
    let arg = exprs::gen_typed(ctx, rng, &I64, 1);
    let v = ctx.fresh();
    stmts.push(format!("let {v} = {mname}::mk({arg})"));
    ctx.push(v, aty.clone());
    if chance(rng, 0.5) {
        let t_expr = exprs::gen_typed(ctx, rng, &aty, 1);
        let n_expr = exprs::gen_typed(ctx, rng, &I64, 1);
        let v2 = ctx.fresh();
        stmts.push(format!("let {v2} = ({t_expr}, {n_expr})"));
        ctx.push(v2, GenType::Tuple(vec![aty, I64]));
    }
    stats.abstract_value = true;
    stmts
}

#[cfg(test)]
mod test {
    use crate::{files, generate::gen_program, mutate::Rng};

    /// `name` as a whole name somewhere in `text`.
    fn names(text: &str, name: &str) -> bool {
        let part = |c: char| c.is_alphanumeric() || c == '_' || c == ':';
        text.match_indices(name).any(|(i, _)| {
            !text[..i].ends_with(part) && !text[i + name.len()..].starts_with(part)
        })
    }

    /// Every main-scope item import is read after it, and a road-0
    /// header names only the earlier modules its module reads.
    #[test]
    fn imports_are_read() {
        let mut rng = Rng::new(1234);
        let (mut imports, mut headers) = (0, 0);
        for _ in 0..300 {
            let prog = gen_program(&mut rng);
            let (main, sections) = files::split(&prog).unwrap();
            for (at, _) in main.match_indices("use m") {
                let end = main[at..].find(';').map_or(main.len(), |e| at + e);
                let stmt = &main[at..end];
                // a generated module is `m` and its index; `use map` is a
                // dynamic module's grant
                if !stmt["use m".len()..].starts_with(|c: char| c.is_ascii_digit()) {
                    continue;
                }
                let name = match stmt.split_once(" as ") {
                    Some((_, alias)) => alias,
                    None => stmt.rsplit("::").next().unwrap(),
                };
                if name != "*" {
                    imports += 1;
                    assert!(names(&main[end..], name), "`{stmt}` is never read: {prog}");
                }
            }
            for (file, text) in &sections {
                let Some((list, _)) =
                    text.strip_prefix("use super::{").and_then(|t| t.split_once("};"))
                else {
                    continue;
                };
                let stem = file.split('.').next();
                let module: String = sections
                    .iter()
                    .filter(|(f, _)| f.split('.').next() == stem)
                    .map(|(_, t)| t.as_str())
                    .collect();
                for m in list.split(", ") {
                    headers += 1;
                    assert!(
                        module.contains(&format!("{m}::")),
                        "{file} imports {m} and never reads it: {prog}"
                    );
                }
            }
        }
        assert!(imports >= 20 && headers >= 20, "{imports} imports, {headers} headers");
    }

    /// Wave 4 module and dynamic-module extensions (cross-module select,
    /// parameterized `B<'a>` `Cast`/`Eq`/`Ord`, 2-hop alias trait targets,
    /// constructor labeled traits, dynamic `sig` opaque/forward typedefs)
    /// typecheck and agree across modes.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn wave4_module_and_dyn_templates_check_and_run() {
        use super::*;
        use crate::{check, check_only};
        use std::time::Duration;

        let timeout = Duration::from_secs(60);
        let mut rng = Rng::new(0x40d5);
        let mut cfg = GenCfg::default();
        cfg.p_abstract = 1.0;
        cfg.p_bare_module = 0.2;
        let (mut saw_xsel, mut saw_bcast, mut saw_alias, mut saw_ctr, mut saw_dyntd) =
            (0, 0, 0, 0, 0);
        for _ in 0..16 {
            let mut ctx = GenCtx::new();
            let mut stats = GenStats::default();
            let mut files = Vec::new();
            let mut stmts = Vec::new();
            for idx in 0..2 {
                let m = gen_module(&mut ctx, &mut rng, &cfg, &mut stats, idx);
                files.extend(m.files);
                stmts.extend(m.stmts);
            }
            stmts.extend(gen_dynamic_module(&mut ctx, &mut rng, &cfg, &mut stats, 0));
            saw_xsel += stats.cross_module_select as usize;
            saw_bcast += stats.param_abstract_cast as usize;
            saw_alias += stats.alias_trait_target as usize;
            saw_ctr += stats.ctor_labeled_trait as usize;
            saw_dyntd += stats.dyn_sig_typedef as usize;
            let body = format!("{{ {}; i64:0 }}", stmts.join("; "));
            let prog = files::render(&body, &files);
            if let Err(e) = check_only(&prog, timeout).await {
                panic!("module template check_only failed: {e}\n{prog}");
            }
            if let Some(d) = check(&prog, timeout).await {
                panic!("module template diverged: {d:?}\n{prog}");
            }
        }
        assert!(saw_xsel >= 4, "cross_module_select: {saw_xsel}");
        assert!(saw_bcast >= 4, "param_abstract_cast: {saw_bcast}");
        assert!(saw_alias >= 4, "alias_trait_target: {saw_alias}");
        assert!(saw_ctr >= 4, "ctor_labeled_trait: {saw_ctr}");
        assert!(saw_dyntd >= 2, "dyn_sig_typedef: {saw_dyntd}");
    }
}
