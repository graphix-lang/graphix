#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
use proc_macro2::TokenStream;
use quote::quote;
use std::{env, path::PathBuf};
use syn::{
    Ident, Pat, Result, Token, parse_macro_input,
    punctuated::{Pair, Punctuated},
    spanned::Spanned,
    token::{self, Comma},
};

/// What an expansion names the package's dependencies through, so a
/// package need not depend on each at a version that unifies.
fn private() -> TokenStream {
    quote! { ::graphix_package::__private }
}

/// A `graphix-package-*` dependency of the calling crate.
struct Dep {
    /// the short name, `graphix-package-` stripped
    name: String,
    optional: bool,
    /// a dev-dependency only
    dev: bool,
}

/// The calling crate, its manifest read once per expansion.
struct Crate {
    root: PathBuf,
    /// the package's short name, `graphix_package_` stripped
    name: String,
    /// `[dependencies]` then `[dev-dependencies]` in document order,
    /// each once, core first
    deps: Vec<Dep>,
    doc: toml_edit::DocumentMut,
}

impl Crate {
    fn load() -> Self {
        let root: PathBuf =
            env::var("CARGO_MANIFEST_DIR").expect("missing manifest dir").into();
        let crate_name = env::var("CARGO_CRATE_NAME").expect("missing crate name");
        let name =
            crate_name.strip_prefix("graphix_package_").unwrap_or(&crate_name).into();
        let doc: toml_edit::DocumentMut =
            std::fs::read_to_string(root.join("Cargo.toml"))
                .expect("failed to read Cargo.toml")
                .parse()
                .expect("failed to parse Cargo.toml");
        let mut deps: Vec<Dep> = vec![];
        for (section, dev) in [("dependencies", false), ("dev-dependencies", true)] {
            let Some(table) = doc.get(section).and_then(|v| v.as_table()) else {
                continue;
            };
            for (key, val) in table.iter() {
                if let Some(short) = key.strip_prefix("graphix-package-")
                    && !deps.iter().any(|d| d.name == short)
                {
                    let optional =
                        val.get("optional").and_then(|o| o.as_bool()).unwrap_or(false);
                    deps.push(Dep { name: short.into(), optional, dev });
                }
            }
        }
        if let Some(pos) = deps.iter().position(|d| d.name == "core") {
            let core = deps.remove(pos);
            deps.insert(0, core);
        }
        Crate { root, name, deps, doc }
    }

    /// the dependencies `register` reaches: never a dev-dependency
    fn runtime(&self) -> impl Iterator<Item = &Dep> {
        self.deps.iter().filter(|d| !d.dev)
    }

    fn graphix_src(&self) -> PathBuf {
        self.root.join("src").join("graphix")
    }
}

/* example
defpackage! {
    builtins => [
        Foo,
        submod::Bar,
    ],
    is_custom => |gx, env, e| {
        todo!()
    },
    init_custom => |gx, env, stop, e, run_on_main| {
        todo!()
    },
    registered => || {
        todo!()
    },
}
*/

struct BuiltinEntry {
    reg_type: syn::Type,
}

impl syn::parse::Parse for BuiltinEntry {
    fn parse(input: syn::parse::ParseStream) -> Result<Self> {
        let reg_type: syn::Type = input.parse()?;
        Ok(BuiltinEntry { reg_type })
    }
}

struct DefPackage {
    builtins: Vec<BuiltinEntry>,
    /// `is_custom` and `init_custom`, which make sense only together
    custom: Option<(syn::ExprClosure, syn::ExprClosure)>,
    /// `shutdown`, run as the process ends
    shutdown: Option<syn::ExprClosure>,
    /// `output_chosen`, told whether this package's display shows the output
    output_chosen: Option<syn::ExprClosure>,
    /// `registered`, run once the package's builtins are registered: what
    /// its Rust side tells the compiler beyond them
    registered: Option<syn::ExprClosure>,
}

impl syn::parse::Parse for DefPackage {
    fn parse(input: syn::parse::ParseStream) -> Result<Self> {
        let mut builtins = None;
        let mut is_custom = None;
        let mut init_custom = None;
        let mut shutdown = None;
        let mut output_chosen = None;
        let mut registered = None;
        while !input.is_empty() {
            let key: Ident = input.parse()?;
            let _arrow: Token![=>] = input.parse()?;
            let repeated = if key == "builtins" {
                let content;
                let _bracket: token::Bracket = syn::bracketed!(content in input);
                let b = content
                    .parse_terminated(BuiltinEntry::parse, Token![,])?
                    .into_pairs()
                    .map(|p| p.into_value())
                    .collect();
                builtins.replace(b).is_some()
            } else if key == "is_custom" {
                is_custom.replace(input.parse::<syn::ExprClosure>()?).is_some()
            } else if key == "init_custom" {
                init_custom.replace(input.parse::<syn::ExprClosure>()?).is_some()
            } else if key == "shutdown" {
                shutdown.replace(input.parse::<syn::ExprClosure>()?).is_some()
            } else if key == "output_chosen" {
                output_chosen.replace(input.parse::<syn::ExprClosure>()?).is_some()
            } else if key == "registered" {
                registered.replace(input.parse::<syn::ExprClosure>()?).is_some()
            } else {
                return Err(syn::Error::new(key.span(), "unknown key"));
            };
            if repeated {
                return Err(syn::Error::new(key.span(), format!("{key} is given twice")));
            }
            if !input.is_empty() {
                let _comma: Option<Token![,]> = input.parse()?;
            }
        }
        let custom = match (is_custom, init_custom) {
            (Some(is), Some(init)) => Some((is, init)),
            (None, None) => None,
            (Some(is), None) => {
                return Err(syn::Error::new_spanned(is, "is_custom needs init_custom"));
            }
            (None, Some(init)) => {
                return Err(syn::Error::new_spanned(init, "init_custom needs is_custom"));
            }
        };
        Ok(DefPackage {
            builtins: builtins.unwrap_or_default(),
            custom,
            shutdown,
            output_chosen,
            registered,
        })
    }
}

/// Lowercase Graphix keywords and reserved bindings that cannot name a module.
/// Uppercase reserved words are already rejected by `[a-z][_a-z0-9]*`.
const RESERVED_MODULE_NAMES: &[&str] = &[
    "mod", "let", "select", "type", "fn", "cast", "never", "if", "use", "rec", "catch",
    "try", "pub", "trait", "impl", "seq", "seqq", "until", "live", "mut", "on", "fresh",
    "await", "true", "false", "null", "bytes", "any", "self", "super", "package",
    "abort",
];

fn validate_module_name(name: &str) -> std::result::Result<(), String> {
    let valid = name.starts_with(|ch: char| ch.is_ascii_lowercase())
        && name
            .chars()
            .all(|ch| ch == '_' || ch.is_ascii_lowercase() || ch.is_ascii_digit());
    if !valid {
        return Err(format!(
            "invalid graphix package module name '{name}': must match [a-z][_a-z0-9]*"
        ));
    }
    if RESERVED_MODULE_NAMES.contains(&name) {
        return Err(format!(
            "invalid graphix package module name '{name}': reserved word"
        ));
    }
    Ok(())
}

fn check_invariants(c: &Crate) {
    if let Err(msg) = validate_module_name(&c.name) {
        panic!("{msg}");
    }
    let src = c.root.join("src");
    let bins = c
        .doc
        .get("bin")
        .and_then(|b| b.as_array_of_tables())
        .is_some_and(|b| !b.is_empty());
    if bins || src.join("main.rs").exists() || src.join("bin").is_dir() {
        panic!("graphix package crates may not have binary targets")
    }
    if c.doc.get("lib").is_none() && !src.join("lib.rs").exists() {
        panic!("graphix package crates must have a lib target")
    }
    // the package is named for its crate everywhere: here, in the packed
    // sources graphix-ast-pack keys by the package name, and in the crate
    // paths package_crate_ident builds
    if c.doc.get("lib").and_then(|l| l.get("name")).is_some() {
        panic!("graphix package crates may not rename their lib target")
    }
    if !c.graphix_src().is_dir() {
        panic!("graphix projects must have a src/graphix directory")
    }
    if c.graphix_src().join("main.gxi").exists() {
        panic!(
            "graphix packages may not have a src/graphix/main.gxi; standalone binaries \
             embed main.gx without an interface — put shared types in mod.gxi"
        )
    }
    if c.name != "core" && !c.runtime().any(|d| d.name == "core") {
        panic!("graphix packages must depend on graphix-package-core")
    }
    let build = match c.doc.get("package").and_then(|p| p.get("build")) {
        None => c.root.join("build.rs").exists(),
        Some(b) => b.as_bool() != Some(false),
    };
    let packer = c
        .doc
        .get("build-dependencies")
        .and_then(|b| b.as_table_like())
        .is_some_and(|b| b.contains_key("graphix-ast-pack"));
    if !build || !packer {
        panic!(
            "graphix packages must pack their graphix source at build time: add a \
             build.rs whose main calls graphix_ast_pack::emit(), and graphix-ast-pack \
             under [build-dependencies]"
        )
    }
}

fn package_crate_ident(short: &str) -> syn::Ident {
    syn::Ident::new(
        &format!("graphix_package_{}", short.replace('-', "_")),
        proc_macro2::Span::call_site(),
    )
}

/// Generate the per-crate TEST_REGISTER (a const slice of `&dyn Package`
/// instances) from Cargo.toml deps, dev-dependencies included, and the
/// crate itself, core first.
fn test_harness(c: &Crate) -> TokenStream {
    let mut names: Vec<&str> = vec!["core"];
    names.extend(c.deps.iter().map(|d| d.name.as_str()).filter(|n| *n != "core"));
    if !names.contains(&c.name.as_str()) {
        names.push(&c.name);
    }
    let refs = names.iter().map(|name| {
        if *name == c.name {
            quote! { &crate::P }
        } else {
            let crate_ident = package_crate_ident(name);
            quote! { &#crate_ident::P }
        }
    });
    quote! {
        /// Package instances for all dependencies + this crate (for testing).
        #[cfg(test)]
        pub(crate) const TEST_REGISTER:
            &[&dyn ::graphix_package::Package] = &[
            #(#refs),*
        ];
    }
}

// the vfs for this package, decoded from the build.rs AST blob
fn graphix_files() -> Vec<TokenStream> {
    let p = private();
    // Each module stays packed in `VfsEntry.packed` and is decoded when
    // it is resolved.
    vec![quote! {
        {
            const GRAPHIX_AST_BLOB: &[u8] =
                include_bytes!(concat!(env!("OUT_DIR"), "/graphix_ast.pack"));
            for (path, entry) in
                #p::graphix_compiler::expr::serialize::unpack_index(GRAPHIX_AST_BLOB)?
            {
                if modules.contains_key(&path) {
                    #p::anyhow::bail!("duplicate graphix module {path}")
                }
                modules.insert(path, entry);
            }
        }
    }]
}

fn main_program_impl(c: &Crate) -> TokenStream {
    let main = c.graphix_src().join("main.gx");
    if main.exists() {
        let main = main.to_str().expect("the manifest dir is UTF-8");
        quote! {
            fn main_program(&self) -> Option<&'static str> {
                if cfg!(feature = "standalone") {
                    Some(include_str!(#main))
                } else {
                    None
                }
            }
        }
    } else {
        quote! {
            fn main_program(&self) -> Option<&'static str> { None }
        }
    }
}

fn register_builtins(c: &Crate, builtins: &[BuiltinEntry]) -> Vec<TokenStream> {
    let p = private();
    let package_name = &c.name;
    builtins.iter().map(|entry| {
        let reg_type = &entry.reg_type;
        quote! {
            {
                let name: &str = <#reg_type as #p::graphix_compiler::BuiltIn>::NAME;
                if name.contains(|c: char| c != '_' && !c.is_ascii_alphanumeric()) {
                    #p::anyhow::bail!("invalid builtin name {}, must contain only ascii alphanumeric and _", name)
                }
                if !name.strip_prefix(#package_name).is_some_and(|rest| rest.is_empty() || rest.starts_with('_')) {
                    #p::anyhow::bail!("invalid builtin {} name must be the package name {} or start with {}_", name, #package_name, #package_name)
                }
                ctx.register_package_builtin::<#reg_type>(sig::arity_of(name))?
            }
        }
    }).collect()
}

fn check_args(name: &str, mut req: Vec<&'static str>, args: &Punctuated<Pat, Comma>) {
    fn check_arg(name: &str, req: &mut Vec<&'static str>, pat: &Pat) {
        if req.is_empty() {
            panic!("{name} unexpected argument")
        }
        match pat {
            Pat::Ident(i) => {
                let s = i.ident.to_string();
                let s = s.strip_prefix('_').unwrap_or(&s);
                if s == req[0] {
                    req.remove(0);
                } else {
                    panic!("{name} expected arguments {req:?}")
                }
            }
            _ => panic!("{name} expected arguments {req:?}"),
        }
    }
    for arg in args.pairs() {
        match arg {
            Pair::End(i) => {
                check_arg(name, &mut req, i);
            }
            Pair::Punctuated(i, _) => {
                check_arg(name, &mut req, i);
            }
        }
    }
    if !req.is_empty() {
        panic!("{name} missing required arguments {req:?}")
    }
}

/// The package's helpers for its custom display, and the body of
/// `maybe_init_custom`: a package without one claims nothing.
fn custom(
    custom: &Option<(syn::ExprClosure, syn::ExprClosure)>,
) -> (TokenStream, TokenStream) {
    let p = private();
    let Some((is, init)) = custom else {
        return (
            quote! {},
            quote! { Box::pin(async move { Ok(::graphix_package::CustomResult::NotCustom(e)) }) },
        );
    };
    check_args("is_custom", vec!["gx", "env", "e"], &is.inputs);
    check_args(
        "init_custom",
        vec!["gx", "env", "stop", "e", "run_on_main"],
        &init.inputs,
    );
    let (is, init) = (&is.body, &init.body);
    let helpers = quote! {
        impl P {
            // The author's bodies keep their exact signatures; the trait's
            // `maybe_init_custom` orchestrates them.
            #[allow(unused)]
            fn __is_custom(
                gx: &#p::graphix_compiler::rt::GXHandle,
                env: &#p::graphix_compiler::env::Env,
                e: &#p::graphix_compiler::rt::CompExp,
            ) -> bool {
                #is
            }

            #[allow(unused)]
            async fn __init_custom(
                gx: &#p::graphix_compiler::rt::GXHandle,
                env: &#p::graphix_compiler::env::Env,
                stop: ::graphix_package::Stop,
                e: #p::graphix_compiler::rt::CompExp,
                run_on_main: ::graphix_package::MainThreadHandle,
            ) -> #p::anyhow::Result<Box<dyn ::graphix_package::CustomDisplay>> {
                #init
            }
        }
    };
    let body = quote! {
        Box::pin(async move {
            if !P::__is_custom(gx, env, &e) {
                return Ok(::graphix_package::CustomResult::NotCustom(e));
            }
            let (tx, rx) = #p::tokio::sync::oneshot::channel();
            let custom =
                P::__init_custom(gx, env, tx, e, run_on_main.clone())
                    .await?;
            Ok(::graphix_package::CustomResult::Custom(
                ::graphix_package::Cdc { stop: rx, custom },
            ))
        })
    };
    (helpers, body)
}

#[proc_macro]
pub fn defpackage(input: proc_macro::TokenStream) -> proc_macro::TokenStream {
    let c = Crate::load();
    check_invariants(&c);
    let input = parse_macro_input!(input as DefPackage);
    let p = private();
    let register_builtins = register_builtins(&c, &input.builtins);
    let registered = input.registered.as_ref().map(|registered| {
        quote! {
            let registered: fn() = #registered;
            registered();
        }
    });
    let (custom_helpers, maybe_init_custom) = custom(&input.custom);
    let graphix_files = graphix_files();
    let main_program = main_program_impl(&c);
    let shutdown = input.shutdown.as_ref().map(|f| {
        check_args("shutdown", vec![], &f.inputs);
        let body = &f.body;
        quote! { fn shutdown(&self) { #body } }
    });
    let output_chosen = input.output_chosen.as_ref().map(|f| {
        check_args("output_chosen", vec!["gx", "mine"], &f.inputs);
        let body = &f.body;
        quote! {
            fn output_chosen<'a>(
                &'a self,
                gx: &'a #p::graphix_compiler::rt::GXHandle,
                mine: bool,
            ) -> ::std::pin::Pin<Box<dyn ::std::future::Future<Output = ()> + 'a>> {
                Box::pin(async move { #body })
            }
        }
    });
    let test_harness = test_harness(&c);
    let package_name = &c.name;
    let dep_registers = c.runtime().filter(|d| d.name != c.name).map(|d| {
        let crate_ident = package_crate_ident(&d.name);
        quote! {
            ::graphix_package::Package::register(
                &#crate_ident::P,
                ctx,
                modules,
                root_mods,
            )?;
        }
    });
    quote! {
        include!(concat!(env!("OUT_DIR"), "/graphix_sig.rs"));

        pub struct P;

        #custom_helpers

        impl ::graphix_package::Package for P {
            fn register(
                &self,
                ctx: &mut #p::graphix_compiler::ExecState,
                modules: &mut #p::ahash::AHashMap<
                    #p::netidx_core::path::Path,
                    #p::graphix_compiler::expr::VfsEntry,
                >,
                root_mods: &mut ::graphix_package::IndexSet<#p::arcstr::ArcStr>,
            ) -> #p::anyhow::Result<()> {
                if root_mods.contains(#package_name) {
                    return Ok(());
                }
                #(#dep_registers)*
                #(#register_builtins;)*
                #registered
                #(#graphix_files;)*
                root_mods.insert(#p::arcstr::literal!(#package_name));
                ctx.env
                    .package_roots
                    .insert(#p::arcstr::literal!(#package_name));
                Ok(())
            }

            fn maybe_init_custom<'a>(
                &'a self,
                gx: &'a #p::graphix_compiler::rt::GXHandle,
                env: &'a #p::graphix_compiler::env::Env,
                e: #p::graphix_compiler::rt::CompExp,
                run_on_main: &'a ::graphix_package::MainThreadHandle,
            ) -> ::std::pin::Pin<
                Box<
                    dyn ::std::future::Future<
                        Output = #p::anyhow::Result<::graphix_package::CustomResult>,
                    > + 'a,
                >,
            > {
                #maybe_init_custom
            }

            #main_program

            #shutdown

            #output_chosen
        }

        #test_harness
    }
    .into()
}

/// Build `Vec<Box<dyn Package<_>>>` from the calling crate's `graphix-package-*`
/// dependencies (core first). Optional deps are gated on the feature of the
/// same short name. Use in a typed position (`stdlib_packages::<X>()`,
/// `.add_packages(...)`) so `_` resolves.
#[proc_macro]
pub fn packages(_input: proc_macro::TokenStream) -> proc_macro::TokenStream {
    let c = Crate::load();
    let pushes: Vec<TokenStream> = c
        .runtime()
        .map(|Dep { name: short, optional, .. }| {
            let crate_ident = package_crate_ident(short);
            let push = quote! {
                v.push(
                    ::std::boxed::Box::new(#crate_ident::P)
                        as ::std::boxed::Box<dyn ::graphix_package::Package>,
                );
            };
            if *optional {
                quote! { #[cfg(feature = #short)] #push }
            } else {
                push
            }
        })
        .collect();
    quote! {
        {
            // Track Cargo.toml so editing deps re-expands this macro.
            const _: &[u8] =
                include_bytes!(concat!(env!("CARGO_MANIFEST_DIR"), "/Cargo.toml"));
            let mut v: ::std::vec::Vec<
                ::std::boxed::Box<dyn ::graphix_package::Package>,
            > = ::std::vec::Vec::new();
            #(#pushes)*
            v
        }
    }
    .into()
}

/// Build a `const`-compatible `&[&dyn Package]` from the calling crate's
/// `graphix-package-*` dependencies (core first). Only for crates whose graphix
/// deps are all non-optional: array elements cannot be `#[cfg]`-gated.
/// Use as `const X: &[&dyn Package] = graphix_package::package_refs!();`.
#[proc_macro]
pub fn package_refs(_input: proc_macro::TokenStream) -> proc_macro::TokenStream {
    let c = Crate::load();
    let refs: Vec<TokenStream> = c
        .runtime()
        .map(|d| {
            let crate_ident = package_crate_ident(&d.name);
            quote! { &#crate_ident::P }
        })
        .collect();
    quote! {
        {
            const _: &[u8] =
                include_bytes!(concat!(env!("CARGO_MANIFEST_DIR"), "/Cargo.toml"));
            &[ #(#refs),* ]
        }
    }
    .into()
}

#[cfg(test)]
mod test {
    use super::*;
    use std::sync::atomic::{AtomicU64, Ordering};

    static NEXT_ID: AtomicU64 = AtomicU64::new(0);

    struct TempDir(PathBuf);

    impl TempDir {
        fn new(tag: &str) -> Self {
            let n = NEXT_ID.fetch_add(1, Ordering::Relaxed);
            let dir = env::temp_dir()
                .join(format!("graphix-derive-{tag}-{}-{n}", std::process::id()));
            std::fs::create_dir_all(&dir).unwrap();
            Self(dir)
        }
    }

    impl Drop for TempDir {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    fn minimal_crate(root: PathBuf, name: &str) -> Crate {
        std::fs::create_dir_all(root.join("src/graphix")).unwrap();
        std::fs::write(root.join("src/lib.rs"), "").unwrap();
        std::fs::write(root.join("build.rs"), "").unwrap();
        let doc = "[package]\nname = \"graphix-package-ok\"\n\
                   [build-dependencies]\ngraphix-ast-pack = \"0.1\"\n"
            .parse()
            .unwrap();
        Crate {
            root,
            name: name.into(),
            deps: vec![Dep { name: "core".into(), optional: false, dev: false }],
            doc,
        }
    }

    /// The main program is read from the package's own `src/graphix`,
    /// wherever in the crate `defpackage!` is invoked.
    #[test]
    fn the_main_program_is_read_by_its_manifest_path() {
        let root = env::temp_dir().join(format!("graphix-derive-{}", std::process::id()));
        let c = Crate {
            root: root.clone(),
            name: "t".into(),
            deps: vec![],
            doc: Default::default(),
        };
        std::fs::create_dir_all(c.graphix_src()).unwrap();
        let main = c.graphix_src().join("main.gx");
        std::fs::write(&main, "0").unwrap();
        let got = main_program_impl(&c).to_string();
        std::fs::remove_dir_all(&root).unwrap();
        let main = main.to_str().unwrap();
        let want = quote!(include_str!(#main)).to_string();
        assert!(got.contains(&want), "{got}");
    }

    #[test]
    fn validate_module_name_accepts_and_refuses() {
        for ok in ["core", "sys", "netidx_admin", "foo2", "a_b_3"] {
            assert!(validate_module_name(ok).is_ok(), "{ok} should be valid");
        }
        for bad in ["", "2d", "_priv", "Foo", "my-pkg", "select", "on", "null", "mod"] {
            assert!(validate_module_name(bad).is_err(), "{bad} should be refused");
        }
    }

    #[test]
    #[should_panic(expected = "main.gxi")]
    fn check_invariants_refuses_main_gxi() {
        let dir = TempDir::new("main-gxi");
        let c = minimal_crate(dir.0.clone(), "ok");
        std::fs::write(c.graphix_src().join("main.gxi"), "type T = i64;\n").unwrap();
        check_invariants(&c);
    }

    #[test]
    #[should_panic(expected = "invalid graphix package module name")]
    fn check_invariants_refuses_unparseable_module_name() {
        let dir = TempDir::new("bad-name");
        let c = minimal_crate(dir.0.clone(), "2d");
        check_invariants(&c);
    }

    #[test]
    #[should_panic(expected = "reserved word")]
    fn check_invariants_refuses_reserved_module_name() {
        let dir = TempDir::new("reserved-name");
        let c = minimal_crate(dir.0.clone(), "select");
        check_invariants(&c);
    }
}

/// What `#[builtin(..)]` is given.
#[derive(Default)]
struct BuiltinOpts {
    /// `cached`: no fast call, so the node-walk keeps its last answer
    /// while its arguments are stale and fused code never calls it.
    cached: bool,
    /// `ordered(p)`, `ordered(p..=q)`: the parameters whose arguments it
    /// orders, the first and the last.
    ordered: Option<(Ident, Ident)>,
    /// `check = path`: its `EvalCached::check`.
    check: Option<syn::Path>,
    /// `typed`: the function's first two parameters are the env and the
    /// call site's resolved function type, for a builtin its types
    /// direct.
    typed: bool,
    /// `cancel_safe = false`, of an `async fn`: a call in flight when
    /// its arm sleeps finishes, unanswered (`EvalCachedAsync::CANCEL_SAFE`).
    cancel_safe: Option<syn::LitBool>,
    /// `calls = path`, of an `async fn`: how calls made while one is in
    /// flight are run (`EvalCachedAsync::CALLS`).
    calls: Option<syn::Path>,
    /// `data_args(p, ..)`, of an `async fn`: the parameters whose
    /// arguments leave as data (`EvalCachedAsync::DATA_ARGS`).
    data_args: Option<Punctuated<Ident, Comma>>,
    /// `data_result`, of an `async fn`: its answer is data read back as
    /// the call's result type (`EvalCachedAsync::DATA_RESULT`).
    data_result: bool,
}

impl BuiltinOpts {
    /// Whether an option only an `async fn` takes was given.
    fn has_async(&self) -> bool {
        self.cancel_safe.is_some()
            || self.calls.is_some()
            || self.data_args.is_some()
            || self.data_result
    }
}

impl syn::parse::Parse for BuiltinOpts {
    fn parse(input: syn::parse::ParseStream) -> Result<Self> {
        let mut opts = Self::default();
        while !input.is_empty() {
            let key: Ident = input.parse()?;
            match key.to_string().as_str() {
                "cached" => opts.cached = true,
                "typed" => opts.typed = true,
                "ordered" => {
                    let inner;
                    syn::parenthesized!(inner in input);
                    let first: Ident = inner.parse()?;
                    let last = match inner.is_empty() {
                        true => first.clone(),
                        false => {
                            inner.parse::<Token![..=]>()?;
                            inner.parse()?
                        }
                    };
                    opts.ordered = Some((first, last))
                }
                "check" => {
                    input.parse::<Token![=]>()?;
                    opts.check = Some(input.parse()?)
                }
                "cancel_safe" => {
                    input.parse::<Token![=]>()?;
                    opts.cancel_safe = Some(input.parse()?)
                }
                "calls" => {
                    input.parse::<Token![=]>()?;
                    opts.calls = Some(input.parse()?)
                }
                "data_args" => {
                    let inner;
                    syn::parenthesized!(inner in input);
                    opts.data_args = Some(Punctuated::parse_terminated(&inner)?)
                }
                "data_result" => opts.data_result = true,
                _ => {
                    return Err(syn::Error::new(
                        key.span(),
                        "expected `cached`, `typed`, `ordered(p)`, `ordered(p..=q)`, `check = path`, \
                         `cancel_safe = false`, `calls = path`, `data_args(p, ..)` or `data_result`",
                    ));
                }
            }
            if !input.is_empty() {
                input.parse::<Token![,]>()?;
            }
        }
        Ok(opts)
    }
}

fn builtin_impl(opts: BuiltinOpts, f: syn::ItemFn) -> Result<TokenStream> {
    let name = &f.sig.ident;
    if let Some(g) = f.sig.generics.params.first() {
        return Err(syn::Error::new_spanned(g, "a builtin function is not generic"));
    }
    let params = f.sig.inputs.iter().map(|input| match input {
        syn::FnArg::Typed(pt) => match &*pt.pat {
            Pat::Ident(p) if p.by_ref.is_none() && p.subpat.is_none() => {
                Ok((&p.ident, &*pt.ty))
            }
            p => Err(syn::Error::new_spanned(
                p,
                "a builtin's parameter is a name: the one its Graphix signature gives it",
            )),
        },
        syn::FnArg::Receiver(r) => {
            Err(syn::Error::new_spanned(r, "a builtin function takes no `self`"))
        }
    });
    let mut params = params.collect::<Result<Vec<_>>>()?;
    // what a typed builtin takes ahead of its arguments
    let ahead = match opts.typed {
        false => quote! {},
        true if params.len() < 2 => {
            return Err(syn::Error::new_spanned(
                &f.sig,
                "a typed builtin takes the env and the call's function type first",
            ));
        }
        true => {
            params.drain(..2);
            quote! { env, typ, }
        }
    };
    if let Some(check) = opts.check.as_ref().filter(|_| opts.typed) {
        return Err(syn::Error::new_spanned(check, "a typed builtin has no `check`"));
    }
    if let Some((p, _)) = opts.ordered.as_ref().filter(|_| opts.typed) {
        return Err(syn::Error::new_spanned(p, "a typed builtin is not `ordered`"));
    }
    let syn::ReturnType::Type(_, ret) = &f.sig.output else {
        return Err(syn::Error::new_spanned(
            &f.sig,
            "a builtin answers a value: give it a return type",
        ));
    };
    let vis = &f.vis;
    let lit = name.to_string();
    let names = params.iter().map(|(n, _)| n).collect::<Vec<_>>();
    let fast = quote::format_ident!("__{name}_fast");
    let ev = quote::format_ident!("__{name}_ev");
    // spanned as the function is, so that what its signature lacks is
    // reported there, by name
    let at = name.span();
    let sig = quote::quote_spanned! { at => crate::sig::#name };
    // one name for the wrapper's argument slice, whatever hygiene the
    // function's own name carries (a `macro_rules!` may have written it)
    let args = quote::format_ident!("__args");
    let take = quote::quote_spanned! { at =>
        let #sig::Args { #(#names),* } = #sig::args(#args);
    };
    let arg = quote! { ::graphix_compiler::arg };
    let core = quote! { ::graphix_package_core };
    let said = |n: &Ident| n.to_string().trim_start_matches("r#").to_string();
    // each read is spanned at its parameter's type, and the answer at the
    // return type: a type that fits neither way is reported there
    let reads = params.iter().map(|(n, t)| {
        let said = said(n);
        quote::quote_spanned! { t.span() =>
            let #n = (&#arg::Read::<_, #sig::kind::#n, #t>::new(#n)).read(#lit, #said)?;
        }
    });
    let answered = quote::quote_spanned! { ret.span() => #arg::Wrote::<#sig::Ret, #ret> };
    if f.sig.asyncness.is_some() {
        if opts.cached || opts.typed || opts.ordered.is_some() || opts.check.is_some() {
            return Err(syn::Error::new_spanned(
                &f.sig,
                "an async builtin takes `cancel_safe = false`, `calls = path`, \
                 `data_args(p, ..)` and `data_result` only",
            ));
        }
        let tys = params.iter().map(|(_, t)| t).collect::<Vec<_>>();
        let taken = params.iter().map(|(n, t)| {
            let said = said(n);
            quote::quote_spanned! { t.span() =>
                let #n = (&#arg::Read::<_, #sig::kind::#n, #t>::new(
                    cached.value(#sig::index::#n)?,
                ))
                .read(#lit, #said)?;
            }
        });
        // every parameter of the signature, by name: one it lacks or one
        // left out does not build
        let held =
            quote::quote_spanned! { at => let _ = #sig::Args { #(#names: ()),* }; };
        let cancel_safe = opts.cancel_safe.iter();
        let calls = opts.calls.iter();
        let data_args = opts.data_args.iter().map(|ps| {
            let ps = ps.iter();
            quote! { &[#(#sig::index::#ps),*] }
        });
        let data_result = opts.data_result.then(|| quote! { true }).into_iter();
        return Ok(quote! {
            #f

            #[doc(hidden)]
            #[allow(non_camel_case_types)]
            #[derive(Debug, Default)]
            #vis struct #ev;
            #core::unit_image_state!(#ev);

            impl #core::EvalCachedAsync for #ev {
                type Args = (#(#tys,)*);

                const NAME: &str = #lit;
                const BUILT: ::core::option::Option<#arg::Built> = Some(#sig::BUILT);
                #(const CANCEL_SAFE: bool = #cancel_safe;)*
                #(const CALLS: #core::Calls = #calls;)*
                #(const DATA_ARGS: &[usize] = #data_args;)*
                #(const DATA_RESULT: bool = #data_result;)*

                fn prepare_args(
                    &mut self,
                    cached: &#core::CachedVals,
                ) -> ::core::option::Option<Self::Args> {
                    #[allow(unused_imports)]
                    use #arg::{ReadCast as _, ReadExact as _};
                    #held
                    #(#taken)*
                    Some((#(#names,)*))
                }

                fn eval(
                    (#(#names,)*): Self::Args,
                ) -> impl ::core::future::Future<Output = ::netidx_value::Value>
                + ::core::marker::Send {
                    async move {
                        #[allow(unused_imports)]
                        use #arg::{AnswerCast as _, AnswerExact as _};
                        (&#answered::new(#name(#(#names),*).await)).answer()
                    }
                }
            }

            #[doc(hidden)]
            #[allow(non_camel_case_types)]
            #vis type #name = #core::CachedArgsAsync<#ev>;
        });
    }
    if opts.has_async() {
        return Err(syn::Error::new_spanned(
            &f.sig,
            "`cancel_safe`, `calls`, `data_args` and `data_result` are an async \
             builtin's: write an `async fn`",
        ));
    }
    let fastcall = match (opts.cached, opts.typed) {
        (true, _) => quote! { None },
        (false, false) => quote! { Some(::graphix_compiler::FastCall::Plain(#fast)) },
        (false, true) => quote! { Some(::graphix_compiler::FastCall::Typed(#fast)) },
    };
    let wrapped = match &opts.ordered {
        None => quote! { #core::CachedArgs<#ev> },
        Some((p, q)) => quote! {
            #core::CachedArgs<
                #core::OrderChecked<#ev, { #sig::index::#p }, { #sig::end::#q }>,
            >
        },
    };
    let check = opts.check.iter();
    let body = quote! {
        #[allow(unused_imports)]
        use #arg::{ReadCast as _, ReadExact as _, RetCast as _, RetExact as _};
        #take
        #(#reads)*
        (&#answered::new(#name(#ahead #(#names),*))).ret()
    };
    let value = quote! { ::netidx_value::Value };
    Ok(match opts.typed {
        false => quote! {
            #f

            #[doc(hidden)]
            fn #fast(#args: &[#value]) -> ::core::option::Option<#value> {
                #body
            }

            #core::fast_builtin!(
                @impl #[doc(hidden)] #vis #name, #ev, #lit, #fast, #fastcall, #wrapped
                #(, #check)*; #sig::BUILT
            );
        },
        true => quote! {
            #f

            #[doc(hidden)]
            fn #fast(
                env: &::graphix_compiler::env::Env,
                typ: &::graphix_compiler::typ::FnType,
                #args: &[#value],
            ) -> ::core::option::Option<#value> {
                #body
            }

            #core::typed_fast_builtin!(
                @impl #[doc(hidden)] #vis #name, #ev, #lit, #fast, #fastcall; #sig::BUILT
            );
        },
    })
}

/// A pure builtin from a Rust function named as Graphix binds it
/// (`'pkg_name`), whose parameters are the Graphix signature's by name,
/// in any order. A parameter the signature lacks, one left out, a Rust
/// type that does not read its Graphix type's kind
/// (`graphix_compiler::arg`) and a name the package binds nowhere are
/// compile errors. A parameter that is a string, bytes, an array, a map
/// or anything with parts may also be any `FromValue` type, and such a
/// result any `Into<Value>` one (a derived struct or enum, a `Vec<T>`):
/// it is cloned and converted, and one that does not convert panics,
/// since the two sides then disagree. The variadic arguments are a parameter `args:
/// &[Value]`. The builtin's type is named as the function is: list it in
/// `defpackage!`'s `builtins`.
///
/// `#[builtin(cached)]` gives it no fast call: the node-walk keeps its
/// last answer while its arguments are stale, and fused code never calls
/// it. `ordered(p)` (`ordered(p..=q)`) names the parameters whose
/// arguments it orders, so that a value with no order reaching one
/// through a type the check could not judge logs and answers nothing,
/// `check = path` its `EvalCached::check`, and `typed` says its first two
/// parameters are the `&Env` and the call's resolved `&FnType`.
///
/// On an `async fn` it makes a builtin that answers later
/// (`EvalCachedAsync`): each call's arguments are taken by value when
/// every one has arrived (`ArcStr`, `Value`, the scalars: what is cheap
/// to clone) and the function runs as a task. `cancel_safe = false` and
/// `calls = path` set its `CANCEL_SAFE` and `CALLS`, `data_args(p, ..)`
/// and `data_result` its `DATA_ARGS` and `DATA_RESULT`.
#[proc_macro_attribute]
pub fn builtin(
    attr: proc_macro::TokenStream,
    item: proc_macro::TokenStream,
) -> proc_macro::TokenStream {
    let opts = parse_macro_input!(attr as BuiltinOpts);
    let f = parse_macro_input!(item as syn::ItemFn);
    builtin_impl(opts, f).unwrap_or_else(|e| e.to_compile_error()).into()
}
