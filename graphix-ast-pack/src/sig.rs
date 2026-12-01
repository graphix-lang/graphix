//! The `sig` module a package's build writes for its Rust side: a
//! submodule for each builtin its Graphix source binds, naming the
//! builtin's parameters and the kind of each one's type
//! (`graphix_types::arg`). A builtin that reads its arguments through it
//! is held to its Graphix signature by the Rust compiler.

use anyhow::{Result, bail};
use compact_str::{CompactString, format_compact};
use graphix_types::{
    arg::kind_path,
    expr::{Expr, ExprKind, LambdaBody, LambdaExpr, Sig, SigKind},
    typ::Type,
};
use std::{
    collections::{BTreeMap, btree_map::Entry},
    fmt::{self, Write},
};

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

fn kind(typ: Option<&Type>) -> CompactString {
    let kinds = format_compact!("{ARG}::kind");
    match typ {
        Some(t) => kind_path(&kinds, t),
        None => format_compact!("{kinds}::Any"),
    }
}

/// The more exact of two kinds written for one parameter: the one that
/// is not `Any`, or `Any` where they name different kinds.
fn agreed(a: &CompactString, b: &CompactString) -> CompactString {
    let any = kind(None);
    match (a == &any, b == &any) {
        (true, _) => b.clone(),
        (_, true) => a.clone(),
        (false, false) if a == b => a.clone(),
        (false, false) => any,
    }
}

struct Param {
    name: CompactString,
    kind: CompactString,
}

/// A builtin as one binding of it declares it.
struct Builtin {
    params: Vec<Param>,
    /// The kind of each variadic argument, where it takes them.
    vargs: Option<CompactString>,
    ret: CompactString,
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
            p.kind = agreed(&p.kind, &o.kind)
        }
        if let (Some(v), Some(o)) = (&mut self.vargs, &other.vargs) {
            *v = agreed(v, o)
        }
        self.ret = agreed(&self.ret, &other.ret);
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
        let all = self.params.iter().map(|p| (p.name.as_str(), &p.kind));
        let all = all.chain(self.vargs.iter().map(|k| ("args", k)));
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
            writeln!(out, "            pub type {f} = {k};")?
        }
        writeln!(out, "        }}")?;
        writeln!(out, "        pub type Ret = {};", self.ret)?;
        writeln!(out, "    }}")
    }
}

/// Every builtin the modules of a package bind, by name.
#[derive(Default)]
pub struct Sigs(BTreeMap<CompactString, Builtin>);

impl Sigs {
    /// Take the builtins the interface in `file` binds: a trait's default
    /// bodies are its expressions.
    pub fn add_interface(&mut self, file: &str, sig: &Sig) -> Result<()> {
        sig.iter().try_for_each(|si| match &si.kind {
            SigKind::Trait(t) => t
                .methods
                .iter()
                .filter_map(|m| m.default.as_ref())
                .try_for_each(|body| self.add(file, std::slice::from_ref(body))),
            _ => Ok(()),
        })
    }

    /// Take the builtins the module in `file` binds.
    pub fn add(&mut self, file: &str, exprs: &[Expr]) -> Result<()> {
        exprs.iter().try_for_each(|e| {
            e.fold(Ok(()), &mut |acc: Result<()>, e| {
                acc?;
                let ExprKind::Lambda(l) = &e.kind else { return Ok(()) };
                let LambdaBody::Builtin(name) = &l.body else { return Ok(()) };
                let b = Builtin::of(file, e, l);
                match self.0.entry(CompactString::from(name.as_str())) {
                    Entry::Vacant(v) => {
                        v.insert(b);
                        Ok(())
                    }
                    Entry::Occupied(mut o) => o.get_mut().merge(name, b),
                }
            })
        })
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

    fn sigs(modules: &[&str]) -> Result<String> {
        let mut sigs = Sigs::default();
        for (i, src) in modules.iter().enumerate() {
            let file = format!("m{i}.gx");
            let ori =
                Origin::new(None, Source::Vfs(ArcStr::from(&*file)), ArcStr::from(*src));
            sigs.add(&file, &parser::parse(ori)?)?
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
}
