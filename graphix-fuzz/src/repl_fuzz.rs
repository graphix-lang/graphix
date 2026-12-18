//! Multi-input REPL differential oracle (`repl-check` and `SourceKind::Repl`).
//!
//! Drives 2–4 sequential top-level inputs on ONE `GX` runtime with
//! `CFlag::ReplaceImports` enabled (matching real REPL semantics), checking:
//! - Check vs Build consistency across sequential inputs (`CheckOnly` paused
//!   runtime vs `Interp`),
//! - Interp vs JIT compile and per-cycle trace agreement across all live
//!   roots and captured stdout,
//! - Parallel `typecheck1` & evaluation (`Mode::Par`, `ParMode::Force`) under
//!   `CFlag::ReplaceImports`,
//! - Cross-input settling of open bindings, open lambdas, and type-directed
//!   `Concrete` reads, plus clean rollback on refused inputs.

use crate::{
    ACTIVATION_BUDGET, Containment, Limits, Mode, OracleTier, collapse_numbers, generate,
    mutate, normalize_diag, oracle_tier, parallelism, registration_image_source,
    runtime_config, trace, windowed, write_program,
};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use graphix_compiler::{
    CFlag,
    expr::{ExprId, ExprKind},
    rt::CompRes,
};
use graphix_package_core::testing::TestCtx;
use poolshark::local::LPooled;
use std::{fmt, time::Duration};
use tokio::sync::mpsc;

// XCR claude for claude: [test-gap/medium] A REPL-lane finding is written with this
// header, but `regress` has no route for `repl-v1` files and `graphix-fuzz/findings/`
// holds none, so a fixed REPL finding cannot be promoted into the regression gate.
// CLAUDE.md says every fixed soak finding is promoted as a pin under `findings/`, and
// graphix_fuzz.md "7" describes only program pins. Teach `regress` (and
// `outcome.manifest`) to replay a `repl-v1` file as `repl-check` does, or say where a
// REPL pin goes. (runtime-50)
// 2026-12-17 gemini: Routed // repl-v1: pins in regress and fusecheck through
// repl_fuzz::check_session and repl_fuzz::count_fused; pinned in
// graphix-fuzz/src/test/core.rs::regress_routes_repl_v1_pins and documented in
// design/graphix_fuzz.md.
const HEADER: &str = "// repl-v1:";
const SEP: &str = "// --- input ---";

/// Whether `text` begins with a `// repl-v1:` session header.
pub fn is_repl_session(text: &str) -> bool {
    text.lines().next().is_some_and(|l| l.trim_start().starts_with(HEADER))
}

/// A sequence of top-level REPL inputs evaluated in order on one runtime.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ReplSession {
    pub name: CompactString,
    pub inputs: Vec<ArcStr>,
}

impl ReplSession {
    pub fn new(name: impl Into<CompactString>, inputs: &[&str]) -> Self {
        ReplSession {
            name: name.into(),
            inputs: inputs.iter().map(|s| ArcStr::from(*s)).collect(),
        }
    }

    /// Serialize into a human-readable `.gx` artifact with `// repl-v1:` header
    /// and `// --- input ---` separators.
    pub fn render(&self) -> String {
        let mut out = String::new();
        out.push_str(HEADER);
        out.push(' ');
        out.push_str(&self.name);
        out.push('\n');
        for (i, inp) in self.inputs.iter().enumerate() {
            if i > 0 {
                out.push('\n');
                out.push_str(SEP);
                out.push('\n');
            }
            out.push_str(inp.trim());
        }
        out.push('\n');
        out
    }

    /// Parse a serialized `// repl-v1:` session back into inputs.
    pub fn parse(text: &str) -> Result<Self, String> {
        let mut lines = text.lines();
        let first = lines.next().ok_or_else(|| "empty repl session".to_string())?;
        let name = first
            .strip_prefix(HEADER)
            .ok_or_else(|| "missing `// repl-v1:` header".to_string())?
            .trim();
        let mut inputs = Vec::new();
        let mut cur = String::new();
        for line in lines {
            if line.trim() == SEP {
                let s = cur.trim();
                if !s.is_empty() {
                    inputs.push(ArcStr::from(s));
                }
                cur.clear();
            } else {
                if !cur.is_empty() {
                    cur.push('\n');
                }
                cur.push_str(line);
            }
        }
        let s = cur.trim();
        if !s.is_empty() {
            inputs.push(ArcStr::from(s));
        }
        if inputs.is_empty() {
            return Err("repl session has no inputs".to_string());
        }
        Ok(ReplSession { name: name.into(), inputs })
    }
}

/// Kind of discrepancy found in a multi-input REPL session.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ReplFindingKind {
    CheckVsBuild,
    CompileMismatch,
    TraceMismatch,
    ParDivergence,
    RuntimeErr,
    Timeout,
}

impl fmt::Display for ReplFindingKind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            ReplFindingKind::CheckVsBuild => "check-vs-build",
            ReplFindingKind::CompileMismatch => "compile-mismatch",
            ReplFindingKind::TraceMismatch => "trace-mismatch",
            ReplFindingKind::ParDivergence => "par-divergence",
            ReplFindingKind::RuntimeErr => "runtime-err",
            ReplFindingKind::Timeout => "timeout",
        })
    }
}

/// A confirmed finding on one step of a [`ReplSession`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ReplFinding {
    pub kind: ReplFindingKind,
    pub step: usize,
    pub detail: String,
}

impl ReplFinding {
    /// Coarse dedup key for campaign corpus recording.
    pub fn key(&self) -> String {
        let head = self.detail.lines().next().unwrap_or("");
        let head: String = collapse_numbers(head).chars().take(120).collect();
        format!("Repl {} step#{} {}", self.kind, self.step, head)
    }

    pub fn render(&self) -> String {
        format!("{} (input {}): {}", self.kind, self.step, self.detail)
    }
}

/// Curated multi-input REPL sessions pinning cross-input settling,
/// `ReplaceImports` parallel shadowing, reactive state across inputs, and
/// rollback after refused inputs.
pub fn curated_sessions() -> Vec<ReplSession> {
    vec![
        // Settled fn returns carrying Concrete + NoError cells inside
        // inhabited parameters must be refused on input 2
        ReplSession::new(
            "settled-concrete-union-param",
            &[
                r#"let mk = |u| 'a: Concrete + NoError |x: [i64, 'a]| -> 'a str::parse("\"hello\"")$"#,
                "let f = mk(0)",
                "f(1)",
            ],
        ),
        ReplSession::new(
            "settled-concrete-array-param",
            &[
                r#"let mk = |u| 'a: Concrete + NoError |x: Array<'a>| -> 'a str::parse("\"hello\"")$"#,
                "let f = mk(0)",
            ],
        ),
        ReplSession::new(
            "settled-concrete-fn-param",
            &[
                r#"let mk = |u| 'a: Concrete + NoError |x: fn('a) -> i64| -> 'a str::parse("\"hello\"")$"#,
                "let f = mk(0)",
            ],
        ),
        ReplSession::new(
            "settled-concrete-opt-label",
            &[
                r#"let mk = |u| 'a: Concrete + NoError |#x: 'a = never(), y: i64| -> 'a str::parse("\"hello\"")$"#,
                "let f = mk(0)",
            ],
        ),
        ReplSession::new(
            "settled-concrete-uninhabited-tuple",
            &[
                r#"let mk = |u| 'a: Concrete + NoError |x: ('a, i64)| -> 'a str::parse("\"hello\"")$"#,
                "let f = mk(0)",
                "f((1, 2))",
            ],
        ),
        // Parallel typecheck1 with shadowed imports under ReplaceImports
        ReplSession::new(
            "parallel-replace-imports",
            &[
                "let f = |z| { use array::len; use list::len; (z, len([<1, 2>])) }",
                "{ let a = f(1); let b = f(\"s\"); let c = f(true); (a, b, c) }",
            ],
        ),
        ReplSession::new(
            "sequential-replace-imports",
            &["use array::len", "len([1, 2, 3])", "use list::len", "len([<1, 2>])"],
        ),
        ReplSession::new(
            "replace-let-with-import",
            &["let len = 10", "len + 5", "use array::len", "len([1, 2, 3, 4])"],
        ),
        // Cross-input settling of open bindings and open lambdas
        ReplSession::new(
            "settled-open-binding-refuses-write",
            &["let x = never()", "x <- 1", "let y: i64 = never()", "y <- 42", "y + 1"],
        ),
        ReplSession::new(
            "settled-empty-array-refuses-write",
            &[
                "let e = []",
                "e <- [1]",
                "let a: Array<i64> = []",
                "a <- [1, 2]",
                "array::len(a)",
            ],
        ),
        ReplSession::new(
            "settled-open-lambda-widen-refused",
            &["let mk = |z| |x| x + x", "let h = mk(0); h(1)", "h(2)", "h(1.5)"],
        ),
        ReplSession::new(
            "generic-binding-refuses-narrow-write",
            &["let g = |x| x + x", "g <- |x: i64| x", "(g(1), g(2.5))"],
        ),
        // Cross-input reactive state + fusion + rollback
        ReplSession::new(
            "cross-input-reactive-write-fusion",
            &["let x: i64 = 1; let f = |n: i64| -> i64 n * 3 + x", "f(4)", "x <- 10"],
        ),
        ReplSession::new(
            "cross-input-failed-rollback",
            &["let a = 10", "a + \"bad\"", "a * 2"],
        ),
        ReplSession::new(
            "cross-input-abstract-trait-dispatch",
            &[
                "type W = Abstract<i64>; trait Sh { val sh: fn(self) -> i64 }",
                "impl Sh for W { let sh = |w| w.0 + 1 }",
                "Sh::sh(W(41))",
            ],
        ),
        ReplSession::new(
            "cross-input-uncalled-fn-inner-lambda-array-bottom",
            &[
                "let v0 = array::filter_map([1], |x| null); \
                 let f = |x: i64| array::fold(v0, 42, |a, b| a); \
                 let g = |x: i64| { let _ = |_| 1; x }; \
                 let h = |x: i64| -> Array<i64> throws _ array::map([1, 2], |y| y + x)",
                "(f(3), g(4), h(5))",
            ],
        ),
        ReplSession::new(
            "cross-input-capped-loop-stdout",
            &[
                "let e: Error<Any> = never(); catch(x) e <- x; \
                 let n = 0; n <- e ~ (n + 1); \
                 let _ = (n %? 0)?; \
                 println(\"[n]\")",
                "n + 1",
            ],
        ),
        // Dynamic module reload, failed-reload rollback, and polymorphic host trait closure
        ReplSession::new(
            "dynamic-module-reload-rollback-and-trait",
            &[
                r#"let src: string = "let k = 10";
                   let st = mod d dynamic { sig { trait T { val m: fn(self) -> i64 }; val k: i64 }; source src }"#,
                "impl d::T for i64 { let m = |s| s + 100 }; let host_fn = |x| d::T::m(x); (d::k, host_fn(42))",
                r#"src <- "let k = \"bad\"""#,
                r#"src <- "let k = 25""#,
                "(d::k, host_fn(5))",
            ],
        ),
        // Dynamic module sig/body type-alias shadowing rejected consistently across check & build
        ReplSession::new(
            "dynamic-sig-body-alias-shadow",
            &[
                r#"let st = mod d dynamic { sig { type A = i64; val v: A }; source "type A = string; let v = 1" }; st"#,
                "d::v + 1",
            ],
        ),
        // Simplification 1: settled undecided Concrete & Function bounds at input boundary
        ReplSession::new(
            "settled-undecided-concrete-and-function",
            &[
                r#"let mk_c = |u| 'a: Concrete + NoError |x: 'a| -> 'a str::parse("\"ok\"")$"#,
                "let fc = mk_c(0)",
                "let mk_f = |u| 'a: Function |x: 'a| x",
                "let ff = mk_f(0)",
                "let ok_f = 'a: Function |x: 'a| x; ok_f(|n: i64| n + 1)(41)",
            ],
        ),
        // Redeclared trait isolation across delete/redeclare in REPL
        ReplSession::new(
            "redeclared-trait-isolation",
            &[
                r#"let st1 = mod m dynamic { sig { trait T { val m: fn(self) -> i64 } }; source "let _ = 0" }"#,
                "impl m::T for i64 { let m = |s| s + 100 }; let host_fn = |x| m::T::m(x); host_fn(42)",
                "host_fn(7)",
            ],
        ),
    ]
}

/// Generate a seeded 2–3 input REPL session targeting cross-input settling,
/// `ReplaceImports` parallel shadowing, reactive fusion, typedef/trait
/// evolution, dynamic module reloads, settled `Concrete`/`Function` bounds,
/// and split generated programs.
pub fn gen_repl_session(rng: &mut mutate::Rng) -> ReplSession {
    let tag = rng.next_u64() & 0xffff;
    match rng.below(7) {
        0 => gen_settling_session(rng, tag),
        1 => gen_replace_imports_session(rng, tag),
        2 => gen_reactive_repl_session(rng, tag),
        3 => gen_type_trait_repl_session(rng, tag),
        4 => gen_dyn_mod_repl_session(rng, tag),
        5 => gen_settled_bound_repl_session(rng, tag),
        _ => gen_split_program_session(rng, tag)
            .unwrap_or_else(|| gen_reactive_repl_session(rng, tag)),
    }
}

fn gen_settling_session(rng: &mut mutate::Rng, tag: u64) -> ReplSession {
    let name = format_compact!("repl-settle-{tag:04x}");
    let k = (rng.below(20) as i64) + 1;
    match rng.below(5) {
        // Concrete + NoError cells inside various parameter shapes
        0 => {
            let param = *rng.pick(&[
                "x: [i64, 'a]",
                "x: Array<'a>",
                "x: fn('a) -> i64",
                "#x: 'a = never(), y: i64",
                "x: ('a, i64)",
                "x: {v: 'a, n: i64}",
            ]);
            let call =
                *rng.pick(&["f(1)", "f([1])", "f((1, 2))", "let n: i64 = f(1); n + 1"]);
            ReplSession {
                name,
                inputs: vec![
                    format_compact!(
                        r#"let mk = |u| 'a: Concrete + NoError |{param}| -> 'a str::parse("\"hello\"")$"#
                    )
                    .as_str()
                    .into(),
                    ArcStr::from("let f = mk(0)"),
                    ArcStr::from(call),
                ],
            }
        }
        // Open lambda returned from factory, settled vs decided in input 2
        1 => {
            let body = *rng.pick(&["x + x", "x", "[x, x]", "(x, 1)"]);
            let in2 = if rng.below(2) == 0 {
                format_compact!("let h = mk(0); h({k})")
            } else {
                CompactString::const_new("let h = mk(0)")
            };
            let in3 = *rng.pick(&["h(2)", "h(1.5)", "h(\"s\")", "h(true)"]);
            ReplSession {
                name,
                inputs: vec![
                    format_compact!("let mk = |z| |x| {body}").as_str().into(),
                    in2.as_str().into(),
                    ArcStr::from(in3),
                ],
            }
        }
        // Open binding `never()` / `[]` / annotated union + later write & select
        2 => {
            let (decl, write, read) = match rng.below(3) {
                0 => ("let v = never()", format_compact!("v <- {k}"), "v + 1"),
                1 => ("let v = []", format_compact!("v <- [{k}]"), "array::len(v)"),
                _ => (
                    "let v: [i64, string] = never()",
                    if rng.below(2) == 0 {
                        format_compact!("v <- {k}")
                    } else {
                        CompactString::const_new("v <- \"ok\"")
                    },
                    "select v { i64 as n => n + 1, string as s => str::len(s) }",
                ),
            };
            ReplSession {
                name,
                inputs: vec![
                    ArcStr::from(decl),
                    write.as_str().into(),
                    ArcStr::from(read),
                ],
            }
        }
        // Generic binding written across inputs
        3 => {
            let g_body = *rng.pick(&["x + x", "x", "[x]"]);
            let w_rhs = *rng.pick(&["|x: i64| x", "|x: string| x", "|x| x"]);
            ReplSession {
                name,
                inputs: vec![
                    format_compact!("let g = |x| {g_body}").as_str().into(),
                    format_compact!("g <- {w_rhs}").as_str().into(),
                    format_compact!("(g({k}), g({k}.5))").as_str().into(),
                ],
            }
        }
        // Catch entered alone vs annotated catch + later raise
        _ => {
            let ann = if rng.below(2) == 0 {
                "catch(e) println(\"[e]\")"
            } else {
                "catch(e: Error<ErrChain<`ArrayIndexError(string)>>) println(\"[e]\")"
            };
            ReplSession {
                name,
                inputs: vec![
                    format_compact!("let a = [{k}, {}]", k + 1).as_str().into(),
                    ArcStr::from(ann),
                    ArcStr::from("a[9]?"),
                ],
            }
        }
    }
}

fn gen_replace_imports_session(rng: &mut mutate::Rng, tag: u64) -> ReplSession {
    let name = format_compact!("repl-imports-{tag:04x}");
    let k = (rng.below(10) as i64) + 1;
    match rng.below(4) {
        // Parallel typecheck1 with shadowed `use` inside generic lambda
        0 => {
            let (u1, u2, call_expr) = *rng.pick(&[
                ("use array::len", "use list::len", "len([<1, 2, 3>])"),
                ("use list::len", "use array::len", "len([1, 2, 3])"),
                ("use str::len", "use array::len", "len([1, 2])"),
                ("use array::len", "use str::len", "len(\"abcd\")"),
                (
                    "use array::map",
                    "use list::map",
                    "list::len(map([<1, 2>], |x| x + 1))",
                ),
                ("use list::map", "use array::map", "array::len(map([1, 2], |x| x + 1))"),
            ]);
            ReplSession {
                name,
                inputs: vec![
                    format_compact!("let f = |z| {{ {u1}; {u2}; (z, {call_expr}) }}")
                        .as_str()
                        .into(),
                    format_compact!(
                        "{{ let a = f({k}); let b = f(\"s\"); let c = f(true); \
                         let d = f({k}.5); (a, b, c, d) }}"
                    )
                    .as_str()
                    .into(),
                ],
            }
        }
        // Sequential top-level `use` replacements across 3 inputs
        1 => {
            let (u1, e1, u2, e2) = *rng.pick(&[
                ("use array::len", "len([1, 2, 3])", "use list::len", "len([<1, 2>])"),
                ("use list::len", "len([<1, 2>])", "use str::len", "len(\"hello\")"),
                ("use str::len", "len(\"ab\")", "use array::len", "len([1, 2, 3, 4])"),
            ]);
            ReplSession {
                name,
                inputs: vec![
                    format_compact!("{u1}; {e1}").as_str().into(),
                    ArcStr::from(u2),
                    ArcStr::from(e2),
                ],
            }
        }
        // Shadowing a `let` binding with an import and back again
        2 => ReplSession {
            name,
            inputs: vec![
                format_compact!("let len = {k}; len + 1").as_str().into(),
                ArcStr::from("use array::len; len([1, 2, 3])"),
                format_compact!("let len = {}; len * 2", k + 5).as_str().into(),
            ],
        },
        // Nested generic lambdas both shadowing imports, called in parallel
        _ => ReplSession {
            name,
            inputs: vec![
                ArcStr::from(
                    "let g = |x| { use array::len; use list::len; (x, len([<1>])) }",
                ),
                ArcStr::from(
                    "let h = |y| { use list::len; use array::len; (g(y), len([1, 2])) }",
                ),
                format_compact!("{{ let p = h({k}); let q = h(\"z\"); (p, q) }}")
                    .as_str()
                    .into(),
            ],
        },
    }
}

fn gen_reactive_repl_session(rng: &mut mutate::Rng, tag: u64) -> ReplSession {
    let name = format_compact!("repl-reactive-{tag:04x}");
    let a = (rng.below(15) as i64) + 1;
    let b = (rng.below(15) as i64) + 2;
    let c = (rng.below(15) as i64) + 3;
    match rng.below(3) {
        0 => ReplSession {
            name,
            inputs: vec![
                format_compact!(
                    "let x: i64 = {a}; let xs = [{a}, {b}]; \
                     let f = |n: i64| -> i64 array::fold(xs, n, |acc, v| acc + v * x)"
                )
                .as_str()
                .into(),
                format_compact!("let res = f({c}); res").as_str().into(),
                format_compact!("x <- {}", a + b).as_str().into(),
            ],
        },
        1 => ReplSession {
            name,
            inputs: vec![
                format_compact!(
                    "let s: [`A(i64), `B(string)] = `A({a}); \
                     let view = select s {{ `A(n) => n * 2, `B(t) => str::len(t) }}"
                )
                .as_str()
                .into(),
                ArcStr::from("view + 1"),
                format_compact!("s <- `B(\"len{b}\")").as_str().into(),
            ],
        },
        _ => ReplSession {
            name,
            inputs: vec![
                format_compact!("let acc: i64 = {a}; let r = &mut acc; *r")
                    .as_str()
                    .into(),
                format_compact!("let doubled = acc * 2 + {b}; doubled").as_str().into(),
                format_compact!("*r <- {c}").as_str().into(),
            ],
        },
    }
}

fn gen_type_trait_repl_session(rng: &mut mutate::Rng, tag: u64) -> ReplSession {
    let name = format_compact!("repl-type-{tag:04x}");
    let k = (rng.below(30) as i64) + 1;
    match rng.below(3) {
        0 => ReplSession {
            name,
            inputs: vec![
                ArcStr::from(
                    "type Boxed<'a> = Abstract<'a>; \
                     trait Val { val get: fn(self) -> i64 }",
                ),
                ArcStr::from(
                    "impl Val for Boxed<i64> { let get = |b| b.0 + 1 }; \
                     impl Cast for Boxed<string> {}",
                ),
                format_compact!(
                    "{{ let b = Boxed({k}); let a: Any = b; \
                     (Val::get(b), select cast<Boxed<string>>(a) {{ error as _ => 0, _ => 1 }}) }}"
                )
                .as_str()
                .into(),
            ],
        },
        // Intentional error in middle input to exercise rollback
        1 => ReplSession {
            name,
            inputs: vec![
                format_compact!("type Pair = {{a: i64, b: i64}}; let p: Pair = {{a: {k}, b: 2}}")
                    .as_str()
                    .into(),
                ArcStr::from("let bad: i64 = p.a + \"wrong\""),
                ArcStr::from("p.a * 10 + p.b"),
            ],
        },
        _ => ReplSession {
            name,
            inputs: vec![
                ArcStr::from("type F<'a> = fn(?#x: 'a) -> i64"),
                if rng.below(2) == 0 {
                    ArcStr::from("let bad = |f: F<[i64, string]>| -> F<i64> f")
                } else {
                    ArcStr::from("let ok: F<i64> = |#x: i64 = 1| x + 1")
                },
                format_compact!("let r = {k} + 1; r").as_str().into(),
            ],
        },
    }
}

fn gen_dyn_mod_repl_session(rng: &mut mutate::Rng, tag: u64) -> ReplSession {
    let name = format_compact!("repl-dynmod-{tag:04x}");
    let k = (rng.below(20) as i64) + 1;
    match rng.below(3) {
        // Dynamic module reload + bad reload rollback + recovery reload
        0 => ReplSession {
            name,
            inputs: vec![
                format_compact!(
                    r#"let src: string = "let v = {k}"; let st = mod d dynamic {{ sig {{ val v: i64 }}; source src }}"#
                )
                .as_str()
                .into(),
                ArcStr::from(r#"src <- "let v = \"bad\"""#),
                format_compact!(r#"src <- "let v = {}"; d::v + 1"#, k + 10)
                    .as_str()
                    .into(),
            ],
        },
        // Sig/body type alias shadowing
        1 => {
            let shadow = if rng.below(2) == 0 {
                format_compact!(r#""type A = string; let v = {k}""#)
            } else {
                format_compact!(r#""let v: A = {k}""#)
            };
            ReplSession {
                name,
                inputs: vec![
                    format_compact!(
                        r#"let st = mod d dynamic {{ sig {{ type A = i64; val v: A }}; source {shadow} }}; st"#
                    )
                    .as_str()
                    .into(),
                    ArcStr::from("d::v + 1"),
                ],
            }
        }
        // Host trait impl on dynamic sig trait + polymorphic host closure across reload
        _ => ReplSession {
            name,
            inputs: vec![
                format_compact!(
                    r#"let src: string = "let v = {k}"; let st = mod d dynamic {{ sig {{ trait T {{ val m: fn(self) -> i64 }}; val v: i64 }}; source src }}"#
                )
                .as_str()
                .into(),
                format_compact!(
                    "impl d::T for i64 {{ let m = |s| s + {k} }}; let f = |x| d::T::m(x); f(10)"
                )
                .as_str()
                .into(),
                format_compact!(r#"src <- "let v = {}"; (d::v, f(20))"#, k + 5)
                    .as_str()
                    .into(),
            ],
        },
    }
}

fn gen_settled_bound_repl_session(rng: &mut mutate::Rng, tag: u64) -> ReplSession {
    let name = format_compact!("repl-settled-bound-{tag:04x}");
    let k = (rng.below(25) as i64) + 1;
    match rng.below(3) {
        // Undecided Function-bounded cell settled at input boundary
        0 => ReplSession {
            name,
            inputs: vec![
                ArcStr::from("let mk = |u| 'a: Function |x: 'a| x"),
                ArcStr::from("let h = mk(0)"),
                format_compact!(
                    "let id = 'a: Function |x: 'a| x; id(|n: i64| n + {k})(1)"
                )
                .as_str()
                .into(),
            ],
        },
        // Undecided Concrete-bounded cell via json::read / str::parse
        1 => {
            let expr = if rng.below(2) == 0 {
                r#"json::read("1")$"#
            } else {
                r#"str::parse("1")$"#
            };
            ReplSession {
                name,
                inputs: vec![
                    format_compact!(
                        "let mk = |u| 'a: Concrete + NoError |x: 'a| -> 'a {expr}"
                    )
                    .as_str()
                    .into(),
                    ArcStr::from("let h = mk(0)"),
                    format_compact!("h({k})").as_str().into(),
                ],
            }
        }
        // Concrete/Function binding decided in input 1 then reused in input 2
        _ => ReplSession {
            name,
            inputs: vec![
                format_compact!(
                    "let f = 'a: Function |g: 'a| g; let g1 = f(|x: i64| x + {k})"
                )
                .as_str()
                .into(),
                format_compact!("g1({k})").as_str().into(),
                ArcStr::from("g1(\"bad\")"),
            ],
        },
    }
}

fn gen_split_program_session(rng: &mut mutate::Rng, tag: u64) -> Option<ReplSession> {
    for _ in 0..8 {
        let prog = generate::gen_program(rng);
        if prog.contains("// file-v1:")
            || prog.contains("// schedule-v1:")
            || prog.contains("// callable-v1:")
            || prog.contains("#[")
            || oracle_tier(&prog) != OracleTier::Exact
        {
            continue;
        }
        let Some(root) = mutate::parse_body(&prog) else { continue };
        let ExprKind::Block { exprs } = &root.kind else { continue };
        if exprs.len() < 3 {
            continue;
        }
        let n = exprs.len();
        let parts: Vec<ArcStr> = if n >= 5 && rng.below(2) == 0 {
            let c1 = 1 + rng.below(n - 2);
            let c2 = c1 + 1 + rng.below(n - c1 - 1);
            [&exprs[..c1], &exprs[c1..c2], &exprs[c2..]]
                .into_iter()
                .map(join_stmts)
                .collect()
        } else {
            let c1 = 1 + rng.below(n - 1);
            [&exprs[..c1], &exprs[c1..]].into_iter().map(join_stmts).collect()
        };
        return Some(ReplSession {
            name: format_compact!("repl-split-{tag:04x}"),
            inputs: parts,
        });
    }
    None
}

fn join_stmts(stmts: &[graphix_compiler::expr::Expr]) -> ArcStr {
    let mut s: LPooled<String> = LPooled::take();
    for (i, e) in stmts.iter().enumerate() {
        if i > 0 {
            s.push_str(";\n");
        }
        s.push_str(&e.to_string());
    }
    ArcStr::from(s.as_str())
}

/// Result of one step on a single REPL runtime.
#[derive(Debug, Clone)]
enum StepRun {
    Compiled {
        /// Per live root (in registration order), the normalized epoch recorded
        /// during this step.
        roots: Vec<trace::Epoch>,
        stdout: Vec<trace::Printed>,
        exited: Option<i32>,
    },
    CompileErr(String),
    RuntimeErr(String),
    Timeout(Containment),
}

impl StepRun {
    fn summary(&self) -> String {
        match self {
            StepRun::Compiled { roots, stdout, exited } => {
                let events: usize = roots.iter().map(|e| e.events.len()).sum();
                let capped = roots.iter().any(|e| e.capped);
                format!(
                    "ok(roots={}, events={events}, capped={capped}, prints={}, exit={exited:?})",
                    roots.len(),
                    stdout.len()
                )
            }
            StepRun::CompileErr(e) => {
                let last = e.lines().rev().find(|l| !l.trim().is_empty()).unwrap_or(e);
                format!("compile-err({last})")
            }
            StepRun::RuntimeErr(e) => format!("runtime-err({e})"),
            StepRun::Timeout(c) => format!("timeout({c:?})"),
        }
    }
}

fn step_traces_agree(a: &StepRun, b: &StepRun) -> Result<(), String> {
    let (
        StepRun::Compiled { roots: ar, stdout: ao, exited: ae },
        StepRun::Compiled { roots: br, stdout: bo, exited: be },
    ) = (a, b)
    else {
        return Ok(());
    };
    if ar.len() != br.len() {
        return Err(format!("live root count differs: {} vs {}", ar.len(), br.len()));
    }
    for (ri, (ea, eb)) in ar.iter().zip(br.iter()).enumerate() {
        if ea.capped != eb.capped {
            return Err(format!(
                "root #{ri} cap mismatch: {} vs {}",
                ea.capped, eb.capped
            ));
        }
        if ea.events.len() != eb.events.len() {
            return Err(format!(
                "root #{ri} event count differs: {} vs {} ({:?} vs {:?})",
                ea.events.len(),
                eb.events.len(),
                ea.events,
                eb.events
            ));
        }
        for (ei, ((oa, va), (ob, vb))) in ea.events.iter().zip(&eb.events).enumerate() {
            if oa != ob || !trace::same(va, vb) {
                return Err(format!(
                    "root #{ri} event #{ei} differs: ({oa}, {va}) vs ({ob}, {vb})"
                ));
            }
        }
    }
    if ao != bo {
        return Err(format!("stdout differs: {ao:?} vs {bo:?}"));
    }
    if ae != be {
        return Err(format!("exit differs: {ae:?} vs {be:?}"));
    }
    Ok(())
}

/// Run `sess` on a single REPL runtime configured for `mode` (or CheckOnly when
/// `check_only` is true, in which case the runtime stays paused and never runs
/// cycles).
async fn run_repl(
    sess: &ReplSession,
    mode: Mode,
    check_only: bool,
    timeout: Duration,
) -> Result<Vec<StepRun>, String> {
    let (tx, mut rx) = mpsc::channel(64);
    let sink = graphix_package_core::PrintSink::default();
    let (exit_req, mut exit) = graphix_package_core::ExitRequest::new();
    let seeded = sink.clone();
    let registration = registration_image_source().await;
    let limits = Limits {
        trace: if check_only {
            None
        } else {
            Some((trace::MAX_EVENTS, trace::MAX_CYCLES))
        },
        activations: Some(ACTIVATION_BUDGET),
    };
    let flags = if check_only {
        mode.flags() | CFlag::ReplaceImports | CFlag::CheckOnly
    } else {
        mode.flags() | CFlag::ReplaceImports
    };
    let cfg = runtime_config(vec![], mode, registration, limits, tx, move |ctx| {
        ctx.libstate.set(seeded);
        ctx.libstate.set(exit_req);
    })
    .map_err(|e| format!("repl runtime config failed: {e:?}"))?
    .flags(flags)
    .paused(check_only);
    let drainer = tokio::spawn(async move { while rx.recv().await.is_some() {} });
    let ctx = match tokio::time::timeout(timeout, TestCtx::start(cfg)).await {
        Ok(Ok(ctx)) => ctx,
        Ok(Err(e)) => {
            drainer.abort();
            return Err(format!("repl runtime start failed: {e:?}"));
        }
        Err(_) => {
            drainer.abort();
            return Ok(vec![StepRun::Timeout(Containment::Compile)]);
        }
    };
    // Settle the restored stdlib registration nodes before step 0 compiles so
    // their init cycle cannot race step 0's `compile` and consume 1 cycle of
    // step 0's trace budget.
    if !check_only {
        match tokio::time::timeout(timeout, ctx.rt.trace_wait_idle()).await {
            Ok(Ok(_)) => (),
            Ok(Err(e)) => {
                ctx.rt.abort();
                let _ =
                    tokio::time::timeout(Duration::from_secs(2), ctx.shutdown()).await;
                drainer.abort();
                return Err(format!("repl startup settle failed: {e:#}"));
            }
            Err(_) => {
                ctx.rt.abort();
                let _ =
                    tokio::time::timeout(Duration::from_secs(2), ctx.shutdown()).await;
                drainer.abort();
                return Ok(vec![StepRun::Timeout(Containment::Compile)]);
            }
        }
    }
    let mut held: Vec<CompRes> = Vec::with_capacity(sess.inputs.len());
    let mut live_roots: Vec<ExprId> = Vec::new();
    let mut run_ids = trace::RunIds::default();
    let mut out = Vec::with_capacity(sess.inputs.len());
    let mut aborted = false;

    for (step, input) in sess.inputs.iter().enumerate() {
        let comp =
            match tokio::time::timeout(timeout, ctx.rt.compile(input.clone())).await {
                Ok(Ok(c)) => c,
                Ok(Err(e)) => {
                    if let Some(c) = Containment::from_control(ctx.rt.control()) {
                        out.push(StepRun::Timeout(c));
                        aborted = true;
                        break;
                    }
                    out.push(StepRun::CompileErr(normalize_diag(&format!("{e:#}"))));
                    continue;
                }
                Err(_) => {
                    out.push(StepRun::Timeout(Containment::Compile));
                    aborted = true;
                    break;
                }
            };
        let new_ids: Vec<ExprId> = comp.exprs.iter().map(|e| e.id).collect();
        held.push(comp);
        live_roots.extend(new_ids);
        if check_only {
            out.push(StepRun::Compiled {
                roots: Vec::new(),
                stdout: Vec::new(),
                exited: None,
            });
            continue;
        }
        let seg = match tokio::time::timeout(timeout, ctx.rt.trace_wait_idle()).await {
            Ok(Ok(seg)) => seg,
            Ok(Err(e)) => {
                if let Some(c) = Containment::from_control(ctx.rt.control()) {
                    out.push(StepRun::Timeout(c));
                } else {
                    out.push(StepRun::RuntimeErr(format!("{e:#}")));
                }
                aborted = true;
                break;
            }
            Err(_) => {
                let c = Containment::from_control(ctx.rt.control())
                    .unwrap_or(Containment::Deadline);
                out.push(StepRun::Timeout(c));
                aborted = true;
                break;
            }
        };
        let mut roots = Vec::with_capacity(live_roots.len());
        for &eid in &live_roots {
            let t = trace::Trace::from_segments_with_ids(
                std::slice::from_ref(&seg),
                eid,
                &mut run_ids,
            );
            if let Some(ep) = t.epochs.into_iter().next() {
                roots.push(ep);
            }
        }
        let mut stdout = Vec::new();
        let cycles = sink.take_through(seg.end_cycle);
        if let Some(base) = trace::Epoch::anchor(&seg).or(cycles.first().map(|(c, _)| *c))
        {
            for (cycle, text) in cycles {
                stdout.push(trace::Printed {
                    epoch: step as u32,
                    offset: cycle as i64 - base as i64,
                    text: trace::normalize_text(&text, &mut run_ids).unwrap_or(text),
                });
            }
        }
        stdout.sort();
        let exited = exit.try_recv().ok();
        out.push(StepRun::Compiled { roots, stdout, exited });
        if exited.is_some() {
            break;
        }
    }

    drop(held);
    if aborted {
        ctx.rt.abort();
    }
    let _ = tokio::time::timeout(Duration::from_secs(2), ctx.shutdown()).await;
    drainer.abort();
    Ok(out)
}

/// Compare `sess` across CheckOnly, Interp, JIT, and Par (`ParMode::Force`)
/// runtimes, all with `CFlag::ReplaceImports`.
pub async fn check_repl_session(
    sess: &ReplSession,
    timeout: Duration,
) -> Result<Option<ReplFinding>, String> {
    let check_steps = run_repl(sess, Mode::Interp, true, timeout).await?;
    let interp_steps = run_repl(sess, Mode::Interp, false, timeout).await?;
    let jit_steps = run_repl(sess, Mode::Jit, false, timeout).await?;
    let par_steps = run_repl(sess, Mode::Par, false, timeout).await?;

    let has_build_attr = sess.inputs.iter().any(|s| s.contains("#["));
    let steps = interp_steps
        .len()
        .max(jit_steps.len())
        .max(par_steps.len())
        .max(check_steps.len());

    for i in 0..steps {
        let ck = check_steps.get(i);
        let ip = interp_steps.get(i);
        let jt = jit_steps.get(i);
        let pr = par_steps.get(i);

        // 1. Check vs Build consistency (when no build-only `#[..]` attr)
        if !has_build_attr && let (Some(c), Some(r)) = (ck, ip) {
            match (c, r) {
                (StepRun::Compiled { .. }, StepRun::CompileErr(e)) => {
                    return Ok(Some(ReplFinding {
                        kind: ReplFindingKind::CheckVsBuild,
                        step: i,
                        detail: format!(
                            "check accepted input {i}, interp build refused: {}",
                            e.lines().rev().find(|l| !l.trim().is_empty()).unwrap_or(e)
                        ),
                    }));
                }
                (StepRun::CompileErr(e), StepRun::Compiled { .. }) => {
                    return Ok(Some(ReplFinding {
                        kind: ReplFindingKind::CheckVsBuild,
                        step: i,
                        detail: format!(
                            "check refused input {i}, interp build accepted: {}",
                            e.lines().rev().find(|l| !l.trim().is_empty()).unwrap_or(e)
                        ),
                    }));
                }
                _ => (),
            }
        }

        // 2. Interp vs JIT
        if let (Some(a), Some(b)) = (ip, jt) {
            if let Some(f) = compare_pair(a, b, i, false) {
                return Ok(Some(f));
            }
        } else if ip.is_some() != jt.is_some() {
            // Only flag if neither side stopped early due to budget containment
            let contained = matches!(
                interp_steps.last(),
                Some(StepRun::Timeout(
                    Containment::StackBudget | Containment::ActivationBudget
                ))
            );
            if !contained {
                return Ok(Some(ReplFinding {
                    kind: ReplFindingKind::TraceMismatch,
                    step: i,
                    detail: format!(
                        "session length differs: interp={} vs jit={}",
                        interp_steps.len(),
                        jit_steps.len()
                    ),
                }));
            }
        }

        // 3. Interp vs Par (exercises parallel typecheck1 under ReplaceImports)
        if let (Some(a), Some(b)) = (ip, pr) {
            if let Some(f) = compare_pair(a, b, i, true) {
                return Ok(Some(f));
            }
        }
    }
    Ok(None)
}

fn compare_pair(
    a: &StepRun,
    b: &StepRun,
    step: usize,
    is_par: bool,
) -> Option<ReplFinding> {
    let label = if is_par { "par" } else { "jit" };
    match (a, b) {
        (StepRun::Compiled { .. }, StepRun::Compiled { .. }) => {
            if let Err(diff) = step_traces_agree(a, b) {
                return Some(ReplFinding {
                    kind: if is_par {
                        ReplFindingKind::ParDivergence
                    } else {
                        ReplFindingKind::TraceMismatch
                    },
                    step,
                    detail: format!("interp vs {label}: {diff}"),
                });
            }
            None
        }
        (StepRun::CompileErr(_), StepRun::CompileErr(_)) => None,
        (StepRun::CompileErr(_), StepRun::Compiled { .. })
        | (StepRun::Compiled { .. }, StepRun::CompileErr(_)) => Some(ReplFinding {
            kind: if is_par {
                ReplFindingKind::ParDivergence
            } else {
                ReplFindingKind::CompileMismatch
            },
            step,
            detail: format!("interp={} vs {label}={}", a.summary(), b.summary()),
        }),
        // Node-walk stack/activation budget beside JIT trace is legitimate containment;
        // Par stack budget on either side beside a trace is legitimate thread-stack containment.
        (
            StepRun::Timeout(Containment::StackBudget | Containment::ActivationBudget),
            StepRun::Compiled { .. },
        ) if !is_par => None,
        (StepRun::Timeout(Containment::StackBudget), StepRun::Compiled { .. })
        | (StepRun::Compiled { .. }, StepRun::Timeout(Containment::StackBudget))
            if is_par =>
        {
            None
        }
        (StepRun::Timeout(_), StepRun::Timeout(_)) => None,
        (StepRun::RuntimeErr(e), _) | (_, StepRun::RuntimeErr(e)) => Some(ReplFinding {
            kind: ReplFindingKind::RuntimeErr,
            step,
            detail: format!("interp={} vs {label}={}: {e}", a.summary(), b.summary()),
        }),
        _ => Some(ReplFinding {
            kind: if is_par {
                ReplFindingKind::ParDivergence
            } else {
                ReplFindingKind::Timeout
            },
            step,
            detail: format!("interp={} vs {label}={}", a.summary(), b.summary()),
        }),
    }
}

/// Count total fused regions across all inputs of `sess` in JIT mode
/// (compile only, matching `fusecheck`'s per-pin contract).
pub async fn count_fused(sess: &ReplSession, timeout: Duration) -> Result<u64, String> {
    let (tx, mut rx) = mpsc::channel(64);
    let registration = registration_image_source().await;
    let limits = Limits { trace: None, activations: Some(ACTIVATION_BUDGET) };
    let flags = Mode::Jit.flags() | CFlag::ReplaceImports;
    let cfg = runtime_config(vec![], Mode::Jit, registration, limits, tx, |_| {})
        .map_err(|e| format!("repl fusecheck config: {e:#}"))?
        .flags(flags)
        .paused(true);
    let drainer = tokio::spawn(async move { while rx.recv().await.is_some() {} });
    let ctx = tokio::time::timeout(timeout, TestCtx::start(cfg))
        .await
        .map_err(|_| "repl fusecheck start timed out".to_string())?
        .map_err(|e| format!("repl fusecheck start: {e:#}"))?;
    let mut held: Vec<CompRes> = Vec::with_capacity(sess.inputs.len());
    for inp in &sess.inputs {
        match tokio::time::timeout(timeout, ctx.rt.compile(inp.clone())).await {
            Ok(Ok(res)) => held.push(res),
            Ok(Err(_)) => (),
            Err(_) => {
                ctx.rt.abort();
                let _ =
                    tokio::time::timeout(Duration::from_secs(2), ctx.shutdown()).await;
                drainer.abort();
                return Err("repl fusecheck compile timed out".to_string());
            }
        }
    }
    let fused = tokio::time::timeout(timeout, ctx.rt.fusion_stats())
        .await
        .map_err(|_| "repl fusecheck stats timed out".to_string())?
        .map_err(|e| format!("repl fusecheck stats: {e:#}"))?
        .fused as u64;
    drop(held);
    let _ = tokio::time::timeout(Duration::from_secs(2), ctx.shutdown()).await;
    drainer.abort();
    Ok(fused)
}

/// Gate runner (`graphix-fuzz repl-check [n] [seed]`): runs all curated
/// sessions plus `n` generated sessions in parallel across cores.
pub async fn repl_check(
    n: usize,
    seed: u64,
    timeout: Duration,
) -> (usize, Vec<(ReplSession, ReplFinding)>) {
    let mut sessions = curated_sessions();
    let mut rng = mutate::Rng::new(seed);
    for _ in 0..n {
        sessions.push(gen_repl_session(&mut rng));
    }
    let total = sessions.len();
    let mut findings = Vec::new();
    let job = |i: usize| {
        let s = sessions[i].clone();
        async move { check_repl_session(&s, timeout).await }
    };
    windowed(total, (parallelism() / 2).max(1), job, |i, res| match res {
        Err(e) => findings.push((
            sessions[i].clone(),
            ReplFinding {
                kind: ReplFindingKind::RuntimeErr,
                step: 0,
                detail: format!("worker panicked: {e}"),
            },
        )),
        Ok(Err(e)) => findings.push((
            sessions[i].clone(),
            ReplFinding { kind: ReplFindingKind::RuntimeErr, step: 0, detail: e },
        )),
        Ok(Ok(Some(f))) => findings.push((sessions[i].clone(), f)),
        Ok(Ok(None)) => (),
    })
    .await;
    (total, findings)
}

/// Campaign batch-worker body for `SourceKind::Repl`.
pub(crate) async fn repl_work_order(
    progs: &[String],
    timeout: Duration,
    out: &mut impl std::io::Write,
) {
    for (i, p) in progs.iter().enumerate() {
        let verdict = match ReplSession::parse(p) {
            Err(_) => Some("U"),
            Ok(sess) => match check_repl_session(&sess, timeout).await {
                Ok(None) => None,
                Ok(Some(_)) => Some("O"),
                Err(_) => Some("U"),
            },
        };
        match verdict {
            None => {
                let _ = writeln!(out, "V {i} A");
            }
            Some(v) => {
                let _ = writeln!(out, "V {i} {v}");
                write_program(out, "P", i, p);
            }
        }
        let _ = out.flush();
    }
    let _ = writeln!(out, "CPU {}", crate::self_cpu().as_micros());
    let _ = out.flush();
}

#[cfg(test)]
#[path = "repl_fuzz_test.rs"]
mod tests;
