//! The `sig` module a package's build writes for its Rust side: a
//! submodule for each builtin its Graphix source binds, naming the
//! builtin's parameters and the kind of each one's type
//! (`graphix_types::arg`). A builtin that reads its arguments through it
//! is held to its Graphix signature by the Rust compiler.

use anyhow::{Result, bail};
use arcstr::{ArcStr, literal};
use compact_str::{CompactString, format_compact};
use graphix_types::{
    arg::{Kind, ValKind},
    expr::{
        BindExpr, Expr, ExprKind, ImplExpr, LambdaBody, LambdaExpr, Sig, SigKind,
        TraitExpr,
        declared::{annotate_lambda, method_sig_at},
    },
    typ::Type,
};
use netidx_core::path::Path;
use std::{
    collections::{BTreeMap, btree_map::Entry},
    fmt::{self, Write},
};
use triomphe::Arc;

/// Where a generated module finds the kinds.
const ARG: &str = "::graphix_package::__private::graphix_compiler::arg";

/// A Graphix name as a Rust identifier: itself, raw where Rust reserves
/// it, and with a trailing `_` where Rust has no raw form of it.
pub fn ident(name: &str) -> CompactString {
    const NO_RAW: &[&str] = &["crate", "self", "Self", "super", "_"];
    const RESERVED: &[&str] = &[
        "abstract", "as", "async", "await", "become", "box", "break", "const",
        "continue", "do", "dyn", "else", "enum", "extern", "false", "final", "fn", "for",
        "gen", "if", "impl", "in", "let", "loop", "macro", "match", "mod", "move", "mut",
        "override", "priv", "pub", "ref", "return", "static", "struct", "trait", "true",
        "try", "type", "typeof", "unsafe", "unsized", "use", "virtual", "where", "while",
        "yield",
    ];
    match name {
        n if NO_RAW.contains(&n) => format_compact!("{n}_"),
        n if RESERVED.contains(&n) => format_compact!("r#{n}"),
        n => CompactString::from(n),
    }
}

/// The kind a binding writes for a position, none where it writes no
/// type there.
fn kind(typ: Option<&Type>) -> Option<Kind> {
    typ.map(Kind::of)
}

/// The kind two bindings of a builtin give one position: the one that
/// writes a type decides where the other writes none, and where they
/// write different kinds no one kind reads both.
fn agreed(a: Option<Kind>, b: Option<Kind>) -> Option<Kind> {
    match (a, b) {
        (None, k) | (k, None) => k,
        (Some(a), Some(b)) if a == b => Some(a),
        (Some(Kind::Result(_)), Some(Kind::Result(_))) => {
            Some(Kind::Result(ValKind::Any))
        }
        (Some(_), Some(_)) => Some(Kind::ANY),
    }
}

/// A kind no binding writes is any.
fn path(k: Option<Kind>) -> CompactString {
    k.unwrap_or(Kind::ANY).path(&format_compact!("{ARG}::kind"))
}

fn kind_expr(k: Option<Kind>) -> CompactString {
    k.unwrap_or(Kind::ANY).expr(ARG)
}

struct Param {
    name: CompactString,
    kind: Option<Kind>,
}

/// A builtin as one binding of it declares it.
struct Builtin {
    params: Vec<Param>,
    /// The kind of each variadic argument, where it takes them.
    vargs: Option<Option<Kind>>,
    ret: Option<Kind>,
    /// Where it is bound, for a message.
    at: CompactString,
    /// The binding as written, for the module's doc.
    text: String,
}

impl Builtin {
    fn of(file: &str, e: &Expr, l: &LambdaExpr) -> Self {
        let params = l.args.iter().enumerate().map(|(i, a)| Param {
            name: match a.pattern.single_bind() {
                Some(name) => ident(name),
                None => format_compact!("_{i}"),
            },
            kind: kind(a.constraint.as_ref()),
        });
        let text = format!("{e}").split_whitespace().collect::<Vec<_>>().join(" ");
        Self {
            params: params.collect(),
            vargs: l.vargs.as_ref().map(|t| kind(t.as_ref())),
            ret: kind(l.rtype.as_ref()),
            at: format_compact!("{file}:{}", e.pos.line),
            text,
        }
    }

    /// Fold another binding of the same builtin into this one. They name
    /// the same parameters in the same order, or the Rust side could not
    /// read both.
    fn merge(&mut self, name: &str, other: Self) -> Result<()> {
        let names =
            |b: &Self| b.params.iter().map(|p| p.name.clone()).collect::<Vec<_>>();
        if names(self) != names(&other) || self.vargs.is_some() != other.vargs.is_some() {
            bail!(
                "builtin '{name} is bound with different parameters at {} and at {}: \
                 give them the same names in the same order",
                self.at,
                other.at
            )
        }
        for (p, o) in self.params.iter_mut().zip(&other.params) {
            p.kind = agreed(p.kind, o.kind)
        }
        if let (Some(v), Some(o)) = (&mut self.vargs, &other.vargs) {
            *v = agreed(*v, *o)
        }
        self.ret = agreed(self.ret, other.ret);
        Ok(())
    }

    fn write(&self, out: &mut String, name: &str) -> fmt::Result {
        let n = self.params.len();
        let fields = self.params.iter().map(|p| p.name.as_str()).collect::<Vec<_>>();
        let pattern = match &self.vargs {
            None => fields.join(", "),
            Some(_) if n == 0 => "args @ ..".into(),
            Some(_) => format!("{}, args @ ..", fields.join(", ")),
        };
        let built = match &self.vargs {
            None => fields.join(", "),
            Some(_) if n == 0 => "args".into(),
            Some(_) => format!("{}, args", fields.join(", ")),
        };
        let arity = format!("{ARG}::arity(NAME, {n}, {}, given)", self.vargs.is_some());
        writeln!(out, "    /// `'{name}`, bound at {}: `{}`", self.at, self.text)?;
        writeln!(out, "    pub mod {} {{", ident(name))?;
        writeln!(out, "        pub const NAME: &str = \"{name}\";")?;
        writeln!(out, "        pub const ARITY: usize = {n};")?;
        // the struct `args` answers and the one `args_mut` does, each as
        // (its name, its type there)
        let answers: [(&str, &str); 2] = match (&self.vargs, n) {
            (None, 0) => {
                writeln!(out, "        pub struct Args;")?;
                [("Args", "Args"); 2]
            }
            (None, _) => {
                writeln!(out, "        pub struct Args<T> {{")?;
                for f in &fields {
                    writeln!(out, "            pub {f}: T,")?
                }
                writeln!(out, "        }}")?;
                [("Args", "Args<&T>"), ("Args", "Args<&mut T>")]
            }
            (Some(_), _) => {
                for (st, r) in [("Args", "&'a"), ("ArgsMut", "&'a mut")] {
                    writeln!(out, "        pub struct {st}<'a, T> {{")?;
                    for f in &fields {
                        writeln!(out, "            pub {f}: {r} T,")?
                    }
                    writeln!(out, "            pub args: {r} [T],")?;
                    writeln!(out, "        }}")?
                }
                [("Args", "Args<'_, T>"), ("ArgsMut", "ArgsMut<'_, T>")]
            }
        };
        let make = |st: &str| match (&self.vargs, n) {
            (None, 0) => st.to_string(),
            _ => format!("{st} {{ {built} }}"),
        };
        for ((st, ty), (f, from)) in
            answers.into_iter().zip([("args", "&[T]"), ("args_mut", "&mut [T]")])
        {
            writeln!(out, "        #[inline]")?;
            writeln!(out, "        pub fn {f}<T>(from: {from}) -> {ty} {{")?;
            match (&self.vargs, n) {
                (Some(_), 0) => writeln!(out, "            {st} {{ args: from }}")?,
                _ => {
                    writeln!(out, "            let given = from.len();")?;
                    writeln!(out, "            match from {{")?;
                    writeln!(out, "                [{pattern}] => {},", make(st))?;
                    writeln!(out, "                _ => {arity},")?;
                    writeln!(out, "            }}")?
                }
            }
            writeln!(out, "        }}")?
        }
        let all = self.params.iter().map(|p| (p.name.as_str(), p.kind));
        let all = all.chain(self.vargs.iter().map(|k| ("args", *k)));
        writeln!(out, "        pub mod index {{")?;
        for (i, (f, _)) in all.clone().enumerate() {
            writeln!(out, "            pub const {f}: usize = {i};")?
        }
        writeln!(out, "        }}")?;
        // where each parameter's arguments end: the variadic's never do
        writeln!(out, "        pub mod end {{")?;
        for (i, (f, _)) in all.clone().enumerate() {
            match i < n {
                true => writeln!(out, "            pub const {f}: usize = {};", i + 1)?,
                false => writeln!(out, "            pub const {f}: usize = usize::MAX;")?,
            }
        }
        writeln!(out, "        }}")?;
        writeln!(out, "        pub mod kind {{")?;
        for (f, k) in all {
            writeln!(out, "            pub type {f} = {};", path(k))?
        }
        writeln!(out, "        }}")?;
        writeln!(out, "        pub type Ret = {};", path(self.ret))?;
        let params = self.params.iter().map(|p| kind_expr(p.kind)).collect::<Vec<_>>();
        writeln!(out, "        pub const BUILT: {ARG}::Built = {ARG}::Built {{")?;
        writeln!(out, "            params: &[{}],", params.join(", "))?;
        match self.vargs {
            None => writeln!(out, "            vargs: None,")?,
            Some(k) => writeln!(out, "            vargs: Some({}),", kind_expr(k))?,
        }
        writeln!(out, "            ret: {},", kind_expr(self.ret))?;
        writeln!(out, "        }};")?;
        writeln!(out, "    }}")
    }
}

/// The traits a package declares, by name. A build has no scope to
/// resolve a trait's name in, so an implementation is read as one of
/// the trait of that name here, where there is exactly one: the compiler
/// refuses the binding where that was another trait's
/// (`graphix_types::arg::Built::admits`).
#[derive(Default)]
pub struct Traits<'a>(BTreeMap<&'a str, Vec<&'a TraitExpr>>);

impl<'a> Traits<'a> {
    /// Take the traits the interface `sig` declares.
    pub fn add_interface(&mut self, sig: &'a Sig) {
        for si in sig.iter() {
            if let SigKind::Trait(t) = &si.kind {
                self.0.entry(t.name.name.as_str()).or_default().push(t)
            }
        }
    }

    /// Take the traits the module `exprs` declares, at any depth.
    pub fn add(&mut self, exprs: &'a [Expr]) {
        for e in exprs {
            if let ExprKind::Trait(t) = &e.kind {
                self.0.entry(t.name.name.as_str()).or_default().push(t)
            }
            e.for_each_child(&mut |c| self.add(std::slice::from_ref(c)))
        }
    }

    /// The methods of `im` with each lambda's missing types those its
    /// trait declares for the method, at the implementation's target.
    fn declared(&self, im: &ImplExpr) -> Option<Vec<Expr>> {
        let name = Path::basename(&im.head.trait_name.0)?;
        let [t] = self.0.get(name)?.as_slice() else { return None };
        let head_vars: Vec<ArcStr> =
            im.head.params.iter().map(|tv| tv.name.clone()).collect();
        let methods = im.methods.iter().map(|m| {
            let ExprKind::Bind(b) = &m.kind else { return m.clone() };
            let decl = b
                .pattern
                .single_bind()
                .and_then(|n| t.methods.iter().find(|d| d.name.name == *n));
            let Some(decl) = decl else { return m.clone() };
            let sig = method_sig_at(&decl.typ, &im.head.target);
            let mut m = m.clone();
            m.kind = ExprKind::Bind(Arc::new(BindExpr {
                value: annotate_lambda(&b.value, &sig, &head_vars),
                ..(**b).clone()
            }));
            m
        });
        Some(methods.collect())
    }
}

/// Every builtin the modules of a package bind, by name.
#[derive(Default)]
pub struct Sigs(BTreeMap<CompactString, Builtin>);

impl Sigs {
    /// Take the builtins the interface in `file` binds: a trait's default
    /// bodies are its expressions, each with its method's types.
    pub fn add_interface(
        &mut self,
        file: &str,
        sig: &Sig,
        traits: &Traits,
    ) -> Result<()> {
        sig.iter().try_for_each(|si| match &si.kind {
            SigKind::Trait(t) => t.methods.iter().try_for_each(|m| match &m.default {
                Some(body) => self.add(
                    file,
                    &[annotate_lambda(body, &m.typ, &[literal!("self")])],
                    traits,
                ),
                None => Ok(()),
            }),
            _ => Ok(()),
        })
    }

    /// Take the builtins the module in `file` binds.
    pub fn add(&mut self, file: &str, exprs: &[Expr], traits: &Traits) -> Result<()> {
        exprs.iter().try_for_each(|e| {
            match &e.kind {
                ExprKind::Impl(im) => {
                    return match traits.declared(im) {
                        Some(methods) => self.add(file, &methods, traits),
                        None => self.add(file, &im.methods, traits),
                    };
                }
                ExprKind::Lambda(l) => {
                    if let LambdaBody::Builtin(name) = &l.body {
                        return self.bind(name, Builtin::of(file, e, l));
                    }
                }
                _ => (),
            }
            let mut res = Ok(());
            e.for_each_child(&mut |c| {
                if res.is_ok() {
                    res = self.add(file, std::slice::from_ref(c), traits)
                }
            });
            res
        })
    }

    fn bind(&mut self, name: &str, b: Builtin) -> Result<()> {
        match self.0.entry(CompactString::from(name)) {
            Entry::Vacant(v) => {
                v.insert(b);
                Ok(())
            }
            Entry::Occupied(mut o) => o.get_mut().merge(name, b),
        }
    }

    /// The module, as Rust source.
    pub fn write(&self) -> String {
        let mut out = String::new();
        let body = |out: &mut String| -> fmt::Result {
            writeln!(
                out,
                "// @generated by graphix-ast-pack from src/graphix. Do not edit."
            )?;
            writeln!(
                out,
                "#[allow(dead_code, non_upper_case_globals, non_camel_case_types)]"
            )?;
            writeln!(out, "pub(crate) mod sig {{")?;
            writeln!(
                out,
                "    pub(crate) fn arity_of(name: &str) -> Option<{ARG}::Arity> {{"
            )?;
            writeln!(out, "        match name {{")?;
            for (name, b) in &self.0 {
                writeln!(
                    out,
                    "            \"{name}\" => Some({ARG}::Arity {{ params: {}, variadic: {} }}),",
                    b.params.len(),
                    b.vargs.is_some()
                )?;
            }
            writeln!(out, "            _ => None,")?;
            writeln!(out, "        }}")?;
            writeln!(out, "    }}")?;
            self.0.iter().try_for_each(|(name, b)| b.write(out, name))?;
            writeln!(out, "}}")
        };
        body(&mut out).expect("writing to a String");
        out
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use arcstr::ArcStr;
    use graphix_types::expr::{Origin, Source, parser};

    fn origin(file: &str, src: &str) -> Origin {
        Origin::new(None, Source::Vfs(ArcStr::from(file)), ArcStr::from(src))
    }

    fn sigs(modules: &[&str]) -> Result<String> {
        let parse = |(i, src): (usize, &&str)| {
            let file = format!("m{i}.gx");
            Ok((parser::parse(origin(&file, src))?, file))
        };
        let parsed = modules.iter().enumerate().map(parse).collect::<Result<Vec<_>>>()?;
        let mut traits = Traits::default();
        parsed.iter().for_each(|(exprs, _)| traits.add(exprs));
        let mut sigs = Sigs::default();
        for (exprs, file) in &parsed {
            sigs.add(file, exprs, &traits)?
        }
        Ok(sigs.write())
    }

    fn has(out: &str, lines: &[&str]) {
        for l in lines {
            assert!(out.contains(l), "no `{l}` in\n{out}")
        }
    }

    #[test]
    fn parameters_are_fields_in_call_order() -> Result<()> {
        let out =
            sigs(&["let f = |#n: i64, #pat: string, s: [string, null]| -> bool 'p_f;"])?;
        has(
            &out,
            &[
                "pub mod p_f {",
                "pub const NAME: &str = \"p_f\";",
                "[n, pat, s] => Args { n, pat, s },",
                "arg::arity(NAME, 3, false, given)",
                "pub const pat: usize = 1;",
                "pub type n = ::graphix_package::__private::graphix_compiler::arg::kind::I64;",
                "kind::Nullable<::graphix_package::__private::graphix_compiler::arg::kind::String>;",
                "pub type Ret = ::graphix_package::__private::graphix_compiler::arg::kind::Bool;",
            ],
        );
        Ok(())
    }

    #[test]
    fn the_variadic_is_the_rest() -> Result<()> {
        let out = sigs(&[
            "let join = |#sep: string, @args: string| -> string 'p_join;",
            "let all = |@args: Any| -> bool 'p_all;",
        ])?;
        has(
            &out,
            &[
                "pub args: &'a [T],",
                "pub sep: &'a mut T,",
                "[sep, args @ ..] => Args { sep, args },",
                "arg::arity(NAME, 1, true, given)",
                "Args { args: from }",
                "pub const args: usize = usize::MAX;",
            ],
        );
        Ok(())
    }

    #[test]
    fn no_parameter_is_a_unit() -> Result<()> {
        has(
            &sigs(&["let now = || -> datetime 'p_now;"])?,
            &["pub struct Args;", "[] => Args,"],
        );
        Ok(())
    }

    #[test]
    fn a_name_rust_reserves_is_raw() -> Result<()> {
        let out = sigs(&["let f = |#loop: i64, _: Any, x| -> i64 'p_f;"])?;
        has(&out, &["pub r#loop: T,", "pub _1: T,", "arg::kind::Any;"]);
        Ok(())
    }

    #[test]
    fn two_bindings_of_a_builtin_agree() -> Result<()> {
        let out =
            sigs(&["let f = |a, b| 'p_f;", "let g = |a: i64, b: string| -> bool 'p_f;"])?;
        has(
            &out,
            &[
                "pub type a = ::graphix_package::__private::graphix_compiler::arg::kind::I64;",
                "pub type Ret = ::graphix_package::__private::graphix_compiler::arg::kind::Bool;",
            ],
        );
        let e = sigs(&["let f = |a, b| 'p_f;", "let g = |b, a| 'p_f;"]).unwrap_err();
        assert!(
            format!("{e:#}")
                .contains("bound with different parameters at m0.gx:1 and at m1.gx:1")
        );
        Ok(())
    }

    const KIND: &str = "::graphix_package::__private::graphix_compiler::arg::kind";

    // A type one binding writes decides where another writes none; where
    // one writes a type of any kind, no one kind reads both.
    #[test]
    fn a_written_any_is_any_for_every_binding() -> Result<()> {
        let out = sigs(&[
            "let f = |a: Any, b: i64| -> bool 'p_f;",
            "let g = |a: i64, b: string| -> bool 'p_f;",
        ])?;
        has(
            &out,
            &[
                &format!("pub type a = {KIND}::Any;"),
                &format!("pub type b = {KIND}::Any;"),
                "arg::Kind::Value(::graphix_package::__private::graphix_compiler::arg::ValKind::Any), ::graphix_package::__private::graphix_compiler::arg::Kind::Value(::graphix_package::__private::graphix_compiler::arg::ValKind::Any)],",
                "ret: ::graphix_package::__private::graphix_compiler::arg::Kind::Value(::graphix_package::__private::graphix_compiler::arg::ValKind::One(\"Bool\")),",
            ],
        );
        Ok(())
    }

    #[test]
    fn result_and_null_kinds_are_emitted() -> Result<()> {
        let out = sigs(&[
            "let a = |x: Option<string>| -> Result<u64, `E(string)> 'p_a;",
            "let b = |x: null| -> Result<null, `E> 'p_b;",
            "let c = |x: i64| -> [i64, Error<`E>] 'p_c;",
        ])?;
        has(
            &out,
            &[
                &format!("pub type x = {KIND}::Nullable<{KIND}::String>;"),
                &format!("pub type Ret = {KIND}::Result<{KIND}::U64>;"),
                &format!("pub type x = {KIND}::Null;"),
                &format!("pub type Ret = {KIND}::Result<{KIND}::Null>;"),
                &format!("pub type Ret = {KIND}::Result<{KIND}::I64>;"),
            ],
        );
        Ok(())
    }

    const SEEK: &str = "trait Seek { val seek: fn(self, pos: u64) -> [u64, null]; };";

    // An implementation's method takes its trait's types, `self` its
    // target.
    #[test]
    fn an_impl_method_takes_its_traits_types() -> Result<()> {
        let one =
            format!("{SEEK} impl Seek for string {{ let seek = |s, pos| 'p_seek }};");
        let out = sigs(&[&one])?;
        has(
            &out,
            &[
                &format!("pub type s = {KIND}::String;"),
                &format!("pub type pos = {KIND}::U64;"),
                &format!("pub type Ret = {KIND}::Nullable<{KIND}::U64>;"),
            ],
        );
        let two = format!("{one} impl Seek for i64 {{ let seek = |s, pos| 'p_seek }};");
        let out = sigs(&[&two])?;
        has(
            &out,
            &[
                &format!("pub type s = {KIND}::Any;"),
                &format!("pub type pos = {KIND}::U64;"),
            ],
        );
        Ok(())
    }

    // A trait the package does not declare, or declares twice, gives its
    // implementations no types: the binding's own are all there is.
    #[test]
    fn an_impl_of_a_trait_not_known_keeps_what_it_writes() -> Result<()> {
        let bound = "impl Seek for string { let seek = |s, pos: i64| 'p_seek };";
        let unknown = sigs(&[bound])?;
        let twice = sigs(&[SEEK, &format!("{SEEK} {bound}")])?;
        for out in [unknown, twice] {
            has(
                &out,
                &[
                    &format!("pub type s = {KIND}::Any;"),
                    &format!("pub type pos = {KIND}::I64;"),
                ],
            )
        }
        Ok(())
    }

    // A default body is its method's.
    #[test]
    fn a_default_body_takes_its_methods_types() -> Result<()> {
        let src =
            "trait Seek { val seek: fn(self, pos: u64) -> u64 = |s, pos| 'p_seek; };";
        let sig = parser::parse_sig(origin("m.gxi", src))?;
        let mut traits = Traits::default();
        traits.add_interface(&sig);
        let mut sigs = Sigs::default();
        sigs.add_interface("m.gxi", &sig, &traits)?;
        has(
            &sigs.write(),
            &[
                &format!("pub type s = {KIND}::Any;"),
                &format!("pub type pos = {KIND}::U64;"),
                &format!("pub type Ret = {KIND}::U64;"),
            ],
        );
        Ok(())
    }
}
