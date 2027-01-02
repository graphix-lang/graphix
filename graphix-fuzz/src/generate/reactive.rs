//! Reactive program generation: multi-cycle, injection-driven programs
//! built from quiescing-by-construction templates, paired with a
//! generated [`Schedule`]. Every template quiesces on its own except
//! the deliberate runaway, which the trace budget cuts. The injected
//! inputs enter the [`GenCtx`] vocabulary first, so the sync surface
//! can reference (and shadow) them.

use super::{
    GenCfg, GenCtx, GenType, chance, exprs, funcs,
    types::{self, F64, I64, Label, NumTy},
};
use crate::{
    mutate::Rng,
    schedule::{Lit, Schedule},
};
use compact_str::format_compact;

/// Which reactive shapes one generated program contains.
#[derive(Debug, Default, Clone, Copy)]
pub struct ReactiveStats {
    pub inputs: usize,
    pub epochs: usize,
    pub counters: usize,
    pub accumulators: usize,
    pub cross_cycle: usize,
    pub runaway: bool,
    pub dyn_reload: bool,
    pub slept_arms: usize,
    /// Selects whose sleeping arm let a closure or a reference out to a
    /// reader that never sleeps.
    pub escaped_arms: usize,
    /// Sync subprogram slots embedded.
    pub subprograms: usize,
    /// Block-valued bindings whose body connects to an outer target.
    pub nested_connects: usize,
    /// `seq` ceremonies (busy-drop) emitted.
    pub seqs: usize,
    /// `seqq` ceremonies (queued) emitted.
    pub seqqs: usize,
    /// Ceremonies whose trigger is a burst, so a second trigger lands
    /// while the first run is busy.
    pub burst_ceremonies: usize,
    /// Ceremonies with an `abort(..)` clause.
    pub aborts: usize,
    /// Helpers with a labeled default (select-arm and ceremony helpers).
    pub labeled_calls: usize,
    /// `seqq` ceremonies with a `flush(..)` clause.
    pub flushes: usize,
    /// Ceremonies whose trigger binds a tuple pattern.
    pub tuple_triggers: usize,
    /// Ceremony step reads and waits written `live(..)`.
    pub live_reads: usize,
    /// Sample chains written with the strict `~!`.
    pub strict_samples: usize,
    /// `on` blocks clocked to an injected input.
    pub ons: usize,
    /// `fresh` blocks started over by an injected input.
    pub freshes: usize,
    /// Ceremonies whose run counter fires on every injection.
    pub reliable_ceremonies: usize,
    /// Ceremony steps by kind, in [`STEP_KINDS`] order.
    pub steps: [usize; STEP_KINDS.len()],
    /// Guarded `select` arms whose arm-local `let mut` receives same-cycle `<-` writes.
    pub guarded_writes: usize,
    /// `seq`/`fresh` rebirth around `array::map`/`fold` or `&mut never()`.
    pub rebirth_collections: usize,
    /// Reactive `Map<Box<i64>, i64>` with custom `Cast`/`Eq`/`Ord` mutated via `&mut`.
    pub abstract_maps: usize,
    /// Reactive `[bool, Error<`E>]` streams consumed via `?` and `$`.
    pub bool_err_streams: usize,
    /// Reactive keyed `map::fold` with direct recursive self-calls.
    pub fold_self_maps: usize,
    /// `on` blocks with untaken select arms holding 0-arg calls/`?`/`1/0`/`&mut`.
    pub untaken_on_arms: usize,
}

/// The statement kinds a ceremony body draws from.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StepKind {
    /// `let x = e`: call-free, completes at entry.
    Let,
    /// `let x = h(e)`: an issued call to a generated lambda.
    Call,
    /// `acc <- e`: a generated connect to an outer accumulator.
    Connect,
    /// `{ let y = e; acc <- e }`: statements issued together.
    Block,
    /// `until live(cond)`: a wait on a bool level, read live; now and
    /// then `until (cond)`, which reads the step's entry snapshot.
    Until,
    /// `let t = try { bad(e)? } with(e) { e }`: the error branch taken
    /// on even arguments.
    Try,
    /// `let w = bad(e)?`: an abort path into the enclosing catch.
    Abort,
    /// `println("..")`: a waitable effect whose output the oracle compares.
    Print,
    /// `let w = wr(e); let r = acc * 2`: a call to a callee that writes
    /// `acc`, then a step that reads it.
    Write,
    /// `let d = *ar + e`: a read through a reference to `acc`.
    Deref,
    /// `let v = seq { let q = e; acc <- q; q + e }`: a triggerless machine
    /// as a step, run at the step's entry and waited for.
    Nested,
    /// `let w = await(ev)`: a wait for the next event of an injected
    /// input or of the burst counter, no earlier step of the run read.
    Await,
}

pub const STEP_KINDS: [StepKind; 12] = [
    StepKind::Let,
    StepKind::Call,
    StepKind::Connect,
    StepKind::Block,
    StepKind::Until,
    StepKind::Try,
    StepKind::Abort,
    StepKind::Print,
    StepKind::Write,
    StepKind::Deref,
    StepKind::Nested,
    StepKind::Await,
];

/// Generate one reactive wrapper (schedule header + body) with the
/// default profile. A slice of the lane is metamorphic twin programs.
pub fn gen_reactive_program(rng: &mut Rng) -> String {
    match rng.below(100) {
        0..11 => super::twin::gen_twin_program(rng),
        11..19 => gen_callable_ceremony(rng),
        19..33 => gen_callable_handler(rng),
        33..39 => super::twin::gen_queue_twin(rng),
        39..45 => super::on_twin::gen_on_twin(rng),
        45..51 => super::await_twin::gen_await_twin(rng),
        51..61 => super::dyn_twin::gen_dyn_twin(rng),
        _ => gen_reactive_stats(&GenCfg::default(), rng).0,
    }
}

/// Generate a `callable-v1` program across handler, ceremony, and twin shapes.
pub fn gen_callable_program(rng: &mut Rng) -> String {
    match rng.below(10) {
        0 => gen_callable_ceremony(rng),
        1 => {
            let shape = super::twin::gen_twin_shape(rng);
            super::twin::render_callable_form(&shape)
        }
        _ => gen_callable_handler(rng),
    }
}

/// A callable-form program whose handler exercises embedder callback shapes
/// (both parkable and non-parkable): `on`, `select`, `let mut`, `any`,
/// `count`/`uniq`/`once`/`take`/`skip`/`hold`/`filter_err`,
/// `array::map`/`find`/`fold`, `*ref <-`, standing captures with optional
/// `schedule-v1` capture mutations, `catch`, and fallback forms.
pub fn gen_callable_handler(rng: &mut Rng) -> String {
    use crate::callable::CallSpec;

    let mut ctx = GenCtx::new();
    let flag = chance(rng, 0.25);
    let mutate_captures = chance(rng, 0.6);
    let mut m = String::from(
        "let mut g: i64 = i64:10;\n\
         let g_ref: &mut i64 = &mut g;\n\
         let mut late: i64 = never();\n\
         let late_ref: &mut i64 = &mut late;\n\
         let mut out: i64 = i64:0;\n\
         let out_ref: &mut i64 = &mut out;\n\
         let dyn_cb: [fn(null) -> i64, null] = |u: null| on u { *out_ref <- out + g; out + g };\n\
         let dyn_bot: [fn(null) -> i64, null] = |_: null| never();\n",
    );
    ctx.push("c".into(), I64);
    ctx.push("g".into(), I64);
    if flag {
        ctx.push("b".into(), GenType::Bool);
    }
    ctx.no_catch = true;
    let rand_i64 = exprs::gen_typed(&ctx, rng, &I64, 1);
    let body = match rng.below(19) {
        // `on` block writing outer state
        0 => format!("on c {{ out <- out + c + g; out + ({rand_i64}) }}"),
        // `*ref <-` (`ConnectDeref` Sirius pattern)
        1 => format!("on c {{ *out_ref <- c + g; ({rand_i64}) + c }}"),
        // `on` + `select` + `*ref <-`
        2 => String::from(
            "on c { select c % i64:3 { \
               i64:0 => { *out_ref <- g; i64:10 }, \
               i64:1 => { out <- out + c; i64:20 }, \
               _ => { *out_ref <- c - g; i64:30 } \
             } }",
        ),
        // `let mut` local counter (or multi-write queue)
        3 => {
            if chance(rng, 0.5) {
                String::from(
                    "{ let mut n = i64:0; on c { n <- n + i64:1 }; out <- c ~ (n + g); n }",
                )
            } else {
                String::from(
                    "{ let mut n = i64:0; n <- c; n <- c + i64:1; n <- c + i64:2; n }",
                )
            }
        }
        // `let mut` initialized to `never()`
        4 => String::from("{ let mut m: i64 = never(); m <- c; out <- c ~ (m + g); m }"),
        // `let mut` initialized from standing capture `g`
        5 => String::from(
            "{ let mut acc = g; on c { acc <- acc + c }; out <- c ~ acc; acc }",
        ),
        // `select` with arm state and guard reading standing capture
        6 => String::from(
            "select c { \
               t@ i64:1 => count(t), \
               n if n + g > i64:15 => count(n) + i64:100, \
               n => { let mut k = i64:0; on n { k <- k + n }; k } \
             }",
        ),
        // `any` + standing capture level
        7 => match rng.below(3) {
            0 => String::from("any(c, g)"),
            1 => String::from("g + i64:1"),
            _ => String::from("{ let v = any(c, g); out <- c ~ v; v }"),
        },
        // `count` / `uniq` / `once` / `take` / `skip` / `hold`
        8 => match rng.below(6) {
            0 => String::from("{ let n = count(c); out <- c ~ n; n }"),
            1 => String::from("{ let u = uniq(c / i64:3); out <- u ~ u; u }"),
            2 => String::from("{ let o = once(c); out <- o ~ o; o }"),
            3 => String::from("{ let t = take(#n: i64:2, c); out <- t ~ t; t }"),
            4 => String::from("{ let s = skip(#n: i64:2, c); out <- s ~ s; s }"),
            _ => {
                String::from("hold(#clock: c, select c { i64:1 => i64:1, _ => never() })")
            }
        },
        // Combined stream pipeline
        9 => String::from(
            "{ let a = count(c); let b = uniq(c / i64:2); let o = once(c); \
               let t = take(#n: i64:2, c); let s = skip(#n: i64:1, c); \
               out <- c ~ (a + g); (a, b, o, t, s) }",
        ),
        // `array::map` static and growing slots
        10 => {
            if chance(rng, 0.5) {
                String::from("array::map([i64:1, i64:2, i64:3], |x| count(c ~ x) + g)")
            } else {
                String::from(
                    "array::map(\
                       array::init(select c > i64:0 { true => c % i64:4 + i64:1, false => i64:1 }, |i| i), \
                       |x| count(c ~ x)\
                     )",
                )
            }
        }
        // `array::fold`
        11 => String::from(
            "array::fold([i64:1, i64:2, i64:3], i64:0, |acc, x| acc + x + count(c))",
        ),
        // `array::find` + `*ref <-` (Sirius pattern)
        12 => String::from(
            "on c { \
               let f = opt::or_default(array::find([i64:1, i64:3, i64:7], |x| x >= c), i64:-1); \
               *out_ref <- f + g; \
               f \
             }",
        ),
        // banking & strict sample over late capture
        13 => {
            if chance(rng, 0.5) {
                String::from("c ~ late")
            } else {
                String::from("c ~! late")
            }
        }
        // `filter_err` + `$` unwrap
        14 => {
            if chance(rng, 0.5) {
                String::from(
                    "filter_err(select c == i64:1 { true => error(`Bad), false => c })",
                )
            } else {
                String::from("select c > i64:0 { true => c + g, false => null }$")
            }
        }
        // `catch` (excluded by allowlist — tests non-parkable fallback)
        15 => String::from("{ catch(e) out <- e ~ i64:-1; error(c ~ `X)? }"),
        // Non-parkable fallback forms (`fresh`, `let rec`, `ByRef`+`Deref`, inner `Lambda`, `queue`)
        16 => match rng.below(5) {
            0 => String::from("fresh c { count(c) + g }"),
            1 => String::from(
                "{ let rec f = |n: i64| -> i64 select n { i64:0 => count(c), m => f(m - i64:1) }; f(i64:2) }",
            ),
            2 => String::from("{ let mut loc = c + g; let r = &mut loc; *r }"),
            3 => String::from(
                "{ let f = |x: i64| { let mut s = i64:0; on x { s <- s + x }; s }; f(c) }",
            ),
            _ => String::from("{ let mut done = i64:0; queue(#clock: done, c) }"),
        },
        // `press_cb`-style closure capturing dynamic `f` in a `select` arm
        17 => match rng.below(3) {
            0 => String::from("on c { select c { i64:99 => dyn_cb$(null), _ => g } }"),
            1 => String::from("on c { select c { i64:1 => dyn_cb$(null), _ => g } }"),
            _ => String::from(
                "on c { select c { i64:1 => any(i64:1, dyn_bot$(null)), _ => g } }",
            ),
        },
        // Pure expression / fast builtins over standing capture
        _ => {
            if flag {
                format!(
                    "on c {{ *out_ref <- select b {{ true => c + g, false => c - g }}; ({rand_i64}) }}"
                )
            } else {
                format!(
                    "{{ let s = \"[c]:[g]\"; out <- c ~ (str::len(s) + ({rand_i64})); (str::len(s), ({rand_i64})) }}"
                )
            }
        }
    };
    let params = if flag { "c: i64, b: bool" } else { "c: i64" };
    m.push_str(&format!("let handler = |{params}| {body};\n"));
    m.push_str("let observe = (out, g)\n");
    let pool_vals = [1i64, 2, 1, 12, 0, -3, 9, 4, 7];
    let n_epochs = 2 + rng.below(3);
    let epochs = (0..n_epochs)
        .map(|i| {
            let v = if i < 2 && chance(rng, 0.5) {
                pool_vals[rng.below(pool_vals.len())]
            } else {
                rng.below(21) as i64 - 5
            };
            let mut args = vec![("cx0".to_string(), Lit::I64(v))];
            if flag {
                args.push(("cx1".to_string(), Lit::Bool(chance(rng, 0.5))));
            }
            args
        })
        .collect();
    let spec = CallSpec { handler: "m0::handler".into(), epochs };
    let root_body = if mutate_captures {
        let sched_epochs = (0..1 + rng.below(3))
            .map(|_| {
                vec![
                    ("in0".to_string(), Lit::I64(15 + rng.below(40) as i64)),
                    ("in1".to_string(), Lit::I64(1 + rng.below(15) as i64)),
                ]
            })
            .collect();
        let sched = Schedule { epochs: sched_epochs, ..Schedule::default() };
        let inner = format!(
            "{{ *m0::g_ref <- skip(#n: i64:1, in0); *m0::late_ref <- skip(#n: i64:1, in1); m0::observe }}\n\
             // file-v1: m0.gx\n{m}"
        );
        return sched.render(&spec.render(&inner));
    } else {
        format!("{{ let o = m0::observe; o }}\n// file-v1: m0.gx\n{m}")
    };
    spec.render(&root_body)
}

/// A callable-form program whose handler is a `seq` or `seqq` machine
/// over its arguments (an `i64`, sometimes a `bool` too), dispatched
/// through the embedder's `Callable::call` and in language, 1-4 calls: a
/// call while a run is busy is dropped or queued. The machine's effects
/// land in module state the driver observes.
fn gen_callable_ceremony(rng: &mut Rng) -> String {
    use crate::callable::CallSpec;
    let mut ctx = GenCtx::new();
    let flag = chance(rng, 0.5);
    let (x, h, y) = ("x", "h", "y");
    let mut m = String::from("let mut acc = i64:0;\nlet mut runs = i64:0;\n");
    let hbody = {
        let mark = ctx.mark();
        ctx.push(y.into(), I64);
        let e = exprs::gen_typed(&ctx, rng, &I64, 1);
        ctx.truncate(mark);
        e
    };
    m.push_str(&format!("let {h} = |{y}: i64| -> i64 {hbody};\n"));
    ctx.push(x.into(), I64);
    if flag {
        ctx.push("b".into(), GenType::Bool);
    }
    ctx.no_catch = true;
    let mut steps = Vec::new();
    for i in 0..2 + rng.below(4) {
        let a = format!("a{i}");
        let step = match rng.below(6) {
            0 => format!("let {a} = {}", exprs::gen_typed(&ctx, rng, &I64, 1)),
            1 => format!("let {a} = {h}({})", exprs::gen_typed(&ctx, rng, &I64, 1)),
            2 => format!("acc <- acc + {}", exprs::gen_typed(&ctx, rng, &I64, 1)),
            3 => format!("println(\"[{}]\")", exprs::gen_typed(&ctx, rng, &I64, 1)),
            4 if flag => "until live(b)".into(),
            _ => format!(
                "{{ let {a} = {}; acc <- {a} }}",
                exprs::gen_typed(&ctx, rng, &I64, 1)
            ),
        };
        if step.starts_with(&format!("let {a} ")) {
            ctx.push(a, I64);
        }
        steps.push(step);
    }
    steps.push("runs <- runs + i64:1".into());
    steps.push("null".into());
    let kw = if chance(rng, 0.5) { "seq" } else { "seqq" };
    let params = if flag { "x: i64, b: bool" } else { "x: i64" };
    m.push_str(&format!(
        "let handler = |{params}| -> null {kw} {x} {{\n  {}\n}};\n",
        steps.join(";\n  ")
    ));
    m.push_str("let observe = (acc, runs)\n");
    let epochs = (0..1 + rng.below(4))
        .map(|_| {
            let mut args = vec![("cx0".to_string(), Lit::I64(rng.below(21) as i64 - 10))];
            if flag {
                args.push(("cx1".to_string(), Lit::Bool(chance(rng, 0.6))));
            }
            args
        })
        .collect();
    let spec = CallSpec { handler: "m0::handler".into(), epochs };
    spec.render(&format!("{{ let o = m0::observe; o }}\n// file-v1: m0.gx\n{m}"))
}

pub fn gen_reactive_stats(cfg: &GenCfg, rng: &mut Rng) -> (String, ReactiveStats) {
    // Runaways are generated without inputs or epochs: where an
    // injection lands in a free-running program's cycle stream is
    // wall-clock timing, but a single-burst runaway is cap-cut
    // deterministically from the Compiled anchor.
    if chance(rng, 0.03) {
        return gen_runaway_burst(rng);
    }
    let mut ctx = GenCtx::new();
    let mut stats = ReactiveStats::default();
    let mut stmts: Vec<String> = Vec::new();
    // inputs: 1–2, weighted toward i64, registered before anything else
    let n_inputs = 1 + rng.below(2);
    stats.inputs = n_inputs;
    let mut inputs: Vec<(String, GenType)> = Vec::new();
    for i in 0..n_inputs {
        let ty = match rng.below(10) {
            0..=5 => I64,
            6..=7 => F64,
            _ => GenType::Bool,
        };
        let name = format!("in{i}");
        ctx.push(name.clone(), ty.clone());
        inputs.push((name, ty));
    }
    // `fires_per_injection` collects the i64 results that fire on every injection of
    // their input; the tail is biased through one so injections stay
    // observable.
    let mut fires_per_injection: Vec<String> = Vec::new();
    let mut ndyn = 0usize;
    let n_templates = 1 + rng.below(3);
    for _ in 0..n_templates {
        if chance(rng, 0.20) {
            if cfg.subprogram_depth > 0 && chance(rng, 0.5) {
                // A composed sync subprogram slot. The outer binding never
                // shadows: the live/tail machinery references bindings by
                // name, so a shadow at a different type breaks the tail's typing.
                let mut sub_cfg = cfg.clone();
                sub_cfg.p_shadow = 0.0;
                sub_cfg.p_collision = 0.0;
                let mut gs = super::GenStats::default();
                stmts.push(super::gen_subprogram_stmt(&mut ctx, rng, &sub_cfg, &mut gs));
                stats.subprograms += gs.subprograms;
            } else {
                // a plain sync let over the enriched vocabulary
                let ty = types::random_type(rng, 2);
                let val = exprs::gen_typed(&ctx, rng, &ty, 2);
                let name = ctx.fresh();
                stmts.push(format!("let {name}: {} = {val}", ty.render()));
                ctx.push(name, ty);
            }
            continue;
        }
        match rng.below(20) {
            0 | 1 => counter(&mut ctx, rng, &mut stmts, &mut stats),
            2..=4 => accumulator(
                &mut ctx,
                rng,
                &inputs,
                &mut stmts,
                &mut stats,
                &mut fires_per_injection,
            ),
            5..=7 => cross_cycle(&mut ctx, rng, &inputs, &mut stmts, &mut stats),
            8 => sample_chain(
                &mut ctx,
                rng,
                &inputs,
                &mut stmts,
                &mut stats,
                &mut fires_per_injection,
            ),
            9 | 10 => slept_arm(&mut ctx, rng, &inputs, &mut stmts, &mut stats),
            11 | 12 => nested_connect(
                &mut ctx,
                rng,
                &inputs,
                &mut stmts,
                &mut stats,
                &mut fires_per_injection,
            ),
            13 | 14 => {
                dyn_reload(&mut ctx, rng, &inputs, &mut stmts, &mut stats, &mut ndyn)
            }
            15 => escaped_arm(&mut ctx, rng, &inputs, &mut stmts, &mut stats),
            _ => ceremony(
                &mut ctx,
                rng,
                &inputs,
                &mut stmts,
                &mut stats,
                &mut fires_per_injection,
            ),
        }
    }
    if chance(rng, 0.25) {
        on_block(&mut ctx, rng, &inputs, &mut stmts, &mut stats, &mut fires_per_injection)
    }
    if chance(rng, 0.25) {
        fresh_block(
            &mut ctx,
            rng,
            &inputs,
            &mut stmts,
            &mut stats,
            &mut fires_per_injection,
        )
    }
    if chance(rng, 0.25) {
        guarded_bind_write(&mut ctx, rng, &inputs, &mut stmts, &mut stats)
    }
    if chance(rng, 0.20) {
        rebirth_seq(&mut ctx, rng, &inputs, &mut stmts, &mut stats)
    }
    if chance(rng, 0.30) {
        reactive_stress(&mut ctx, rng, &inputs, &mut stmts, &mut stats)
    }
    // if nothing input-driven landed, add one scalar accumulator
    if fires_per_injection.is_empty() {
        accumulator(
            &mut ctx,
            rng,
            &inputs,
            &mut stmts,
            &mut stats,
            &mut fires_per_injection,
        );
    }
    // tail: start from an input-driven result, mix in other visible
    // scalars
    // every value the program binds prints at each of its fires, so a
    // wrong one diverges though the tail never reads it
    stmts.extend(super::observe(&ctx, n_inputs));
    let tail = {
        let i64s: Vec<String> =
            ctx.vars_of(&I64).into_iter().map(|s| s.to_string()).collect();
        let mut t = fires_per_injection[rng.below(fires_per_injection.len())].clone();
        if !i64s.is_empty() {
            for _ in 0..rng.below(3) {
                let n = &i64s[rng.below(i64s.len())];
                let op = ["+", "-", "*"][rng.below(3)];
                t = format!("({t} {op} {n})");
            }
        }
        t
    };
    let body = if stmts.is_empty() {
        tail
    } else {
        format!("{{ {}; {} }}", stmts.join("; "), tail)
    };
    // The schedule: a geometric epoch draw (mean 4, tail to 12), each
    // epoch injecting a non-empty subset of the inputs. Values stay
    // mild; edges are mutation's job. Budgets scale with the schedule.
    let n_epochs = 1 + super::geo_slots(rng, 3, 11);
    stats.epochs = n_epochs;
    let mut epochs: Vec<Vec<(String, Lit)>> = Vec::with_capacity(n_epochs);
    for _ in 0..n_epochs {
        // one anchor input per epoch, any of them; each other at 70%
        let anchor = rng.below(inputs.len());
        let mut ep = Vec::new();
        for (i, (name, ty)) in inputs.iter().enumerate() {
            if i == anchor || chance(rng, 0.7) {
                ep.push((name.clone(), injection_value(rng, ty)));
            }
        }
        epochs.push(ep);
    }
    // the driver derives the input decls from the schedule, so every
    // input must land in at least one epoch
    for (name, ty) in &inputs {
        if !epochs.iter().any(|ep| ep.iter().any(|(n, _)| n == name)) {
            let i = rng.below(epochs.len());
            epochs[i].push((name.clone(), injection_value(rng, ty)));
        }
    }
    let sched = Schedule {
        epochs,
        max_cycles: crate::trace::MAX_CYCLES + 16 * n_epochs as u64,
        max_events: crate::trace::MAX_EVENTS + 128 * n_epochs,
    };
    (sched.render(&body), stats)
}

fn injection_value(rng: &mut Rng, ty: &GenType) -> Lit {
    match ty {
        GenType::Num(NumTy::I64) => {
            Lit::I64([-3, -1, 0, 1, 2, 3, 5, 7, 12, 100][rng.below(10)])
        }
        GenType::Num(NumTy::F64) => {
            Lit::F64([-2.25, -1.0, 0.0, 0.5, 1.5, 3.0, 10.25][rng.below(7)])
        }
        GenType::Bool => Lit::Bool(rng.below(2) == 0),
        other => unreachable!("no injection literal for {other:?}"),
    }
}

/// A self-clocked bounded counter: moves without any injection,
/// quiesces at a literal limit.
fn counter(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    stmts: &mut Vec<String>,
    st: &mut ReactiveStats,
) {
    let c = ctx.fresh();
    let x = ctx.fresh();
    let k = 1 + rng.below(6);
    stmts.push(format!("let mut {c} = i64:0"));
    stmts.push(format!(
        "select {c} {{ {x} if {x} < i64:{k} => {c} <- ({x} ~ {c}) + i64:1, _ => never() }}"
    ));
    ctx.push(c, I64);
    st.counters += 1;
}

/// A block-valued binding whose body connects to an outer target. The
/// target rides `fires_per_injection`: it accumulates on every injection of its input.
fn nested_connect(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    inputs: &[(String, GenType)],
    stmts: &mut Vec<String>,
    st: &mut ReactiveStats,
    fires_per_injection: &mut Vec<String>,
) {
    let i64s: Vec<&(String, GenType)> =
        inputs.iter().filter(|(_, t)| *t == I64).collect();
    if i64s.is_empty() {
        return accumulator(ctx, rng, inputs, stmts, st, fires_per_injection);
    }
    let (input, _) = i64s[rng.below(i64s.len())];
    st.nested_connects += 1;
    let t = ctx.fresh();
    stmts.push(format!("let mut {t} = i64:0"));
    ctx.push(t.clone(), I64);
    let b = ctx.fresh();
    let inner = ctx.fresh();
    let iv = exprs::gen_typed(ctx, rng, &I64, 2);
    stmts.push(format!(
        "let {b}: i64 = {{ let {inner}: i64 = {iv}; {t} <- {input} ~ ({t} + {inner}); ({inner} + i64:1) }}"
    ));
    ctx.push(b, I64);
    fires_per_injection.push(t);
}

fn accumulator(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    inputs: &[(String, GenType)],
    stmts: &mut Vec<String>,
    st: &mut ReactiveStats,
    fires_per_injection: &mut Vec<String>,
) {
    let (input, ity) = &inputs[rng.below(inputs.len())];
    st.accumulators += 1;
    match ity {
        GenType::Num(NumTy::I64) => match rng.below(4) {
            0 => {
                let a = ctx.fresh();
                stmts.push(format!("let mut {a} = i64:0"));
                stmts.push(format!("{a} <- {input} ~ ({a} + {input})"));
                fires_per_injection.push(a.clone());
                ctx.push(a, I64);
            }
            1 => {
                let d = ctx.fresh();
                let l = ctx.fresh();
                stmts.push(format!("let mut {d}: Array<i64> = []"));
                stmts.push(format!("{d} <- {input} ~ array::push({d}, {input})"));
                stmts.push(format!("let {l} = array::len({d})"));
                fires_per_injection.push(l.clone());
                ctx.push(d, GenType::Array(Box::new(I64)));
                ctx.push(l, I64);
            }
            2 => {
                let s = ctx.fresh();
                let l = ctx.fresh();
                stmts.push(format!("let mut {s} = \"\""));
                stmts.push(format!("{s} <- {input} ~ \"[{s}]x[{input}]\""));
                stmts.push(format!("let {l} = str::len({s})"));
                fires_per_injection.push(l.clone());
                ctx.push(s, GenType::Str);
                ctx.push(l, I64);
            }
            _ => {
                let t = ctx.fresh();
                let m = ctx.fresh();
                stmts.push(format!("let mut {t} = {{ n: i64:0, last: i64:0 }}"));
                stmts.push(format!(
                    "{t} <- {input} ~ {{ {t} with n: {t}.n + i64:1, last: {input} }}"
                ));
                stmts.push(format!("let {m} = {t}.n * i64:100 + {t}.last"));
                fires_per_injection.push(m.clone());
                ctx.push(m, I64);
            }
        },
        GenType::Num(NumTy::F64) => {
            // the f64 accumulator can't join the i64 tail, so a count over
            // the same input carries the observable pulse
            let a = ctx.fresh();
            let m = ctx.fresh();
            stmts.push(format!("let mut {a} = f64:0.0"));
            stmts.push(format!("{a} <- {input} ~ ({a} + {input})"));
            stmts.push(format!("let {m} = count({input})"));
            fires_per_injection.push(m.clone());
            ctx.push(a, F64);
            ctx.push(m, I64);
        }
        GenType::Bool => {
            // count the true injections
            let a = ctx.fresh();
            stmts.push(format!("let mut {a} = i64:0"));
            stmts.push(format!(
                "{a} <- {input} ~ (select {input} {{ true => {a} + i64:1, false => {a} }})"
            ));
            fires_per_injection.push(a.clone());
            ctx.push(a, I64);
        }
        other => unreachable!("no accumulator for input type {other:?}"),
    }
}

/// A cross-cycle builtin over an injected stream.
fn cross_cycle(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    inputs: &[(String, GenType)],
    stmts: &mut Vec<String>,
    st: &mut ReactiveStats,
) {
    let (input, ity) = &inputs[rng.below(inputs.len())];
    st.cross_cycle += 1;
    let b = ctx.fresh();
    let (expr, ty) = match ity {
        GenType::Num(NumTy::I64) => match rng.below(7) {
            0 => (format!("count({input})"), I64),
            1 => (format!("max({input}, i64:{})", rng.below(5)), I64),
            2 => (format!("uniq({input})"), I64),
            3 => (format!("once({input})"), I64),
            4 => (format!("take(#n: i64:{}, {input})", 1 + rng.below(3)), I64),
            5 => (format!("skip(#n: i64:{}, {input})", 1 + rng.below(3)), I64),
            _ => {
                let x = ctx.fresh();
                (format!("filter({input}, |{x}: i64| {x} > i64:{})", rng.below(5)), I64)
            }
        },
        GenType::Num(NumTy::F64) => match rng.below(3) {
            0 => (format!("count({input})"), I64),
            1 => (format!("uniq({input})"), F64),
            _ => (format!("once({input})"), F64),
        },
        GenType::Bool => match rng.below(2) {
            0 => (format!("count({input})"), I64),
            _ => (format!("uniq({input})"), GenType::Bool),
        },
        other => unreachable!("no cross-cycle template for {other:?}"),
    };
    stmts.push(format!("let {b} = {expr}"));
    ctx.push(b, ty);
}

/// A `~` chain: a sync value sampled on the input's events; a third of
/// the time the strict `~!`, which is bottom where the value is absent
/// at the fire, so its cell is not counted on to fire per injection.
fn sample_chain(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    inputs: &[(String, GenType)],
    stmts: &mut Vec<String>,
    st: &mut ReactiveStats,
    fires_per_injection: &mut Vec<String>,
) {
    let (input, _) = &inputs[rng.below(inputs.len())];
    let t = ctx.fresh();
    let val = exprs::gen_typed(ctx, rng, &I64, 2);
    if chance(rng, 1. / 3.) {
        st.strict_samples += 1;
        stmts.push(format!("let {t} = {input} ~! ({val})"));
    } else {
        stmts.push(format!("let {t} = {input} ~ ({val})"));
        fires_per_injection.push(t.clone());
    }
    ctx.push(t, I64);
}

/// An `on` block clocked to an injected input, over the enriched
/// vocabulary: what its body reads is taken at the injection and its
/// constants act once an injection. Its run counter reads nothing but
/// itself, so it fires on every injection wherever the block is not in an
/// arm that sleeps.
fn on_block(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    inputs: &[(String, GenType)],
    stmts: &mut Vec<String>,
    st: &mut ReactiveStats,
    fires_per_injection: &mut Vec<String>,
) {
    let (input, ity) = &inputs[rng.below(inputs.len())];
    st.ons += 1;
    let (n, acc) = (ctx.fresh(), ctx.fresh());
    stmts.push(format!("let mut {n} = i64:0"));
    stmts.push(format!("let mut {acc} = i64:0"));
    let catches = std::mem::replace(&mut ctx.no_catch, true);
    let val = exprs::gen_typed(ctx, rng, &I64, 2);
    let tail = exprs::gen_typed(ctx, rng, &I64, 2);
    ctx.no_catch = catches;
    let i64s = ctx.vars_of(&I64);
    let level = match i64s.is_empty() {
        true => n.clone(),
        false => i64s[rng.below(i64s.len())].to_string(),
    };
    let count = format!("{n} <- {n} + i64:1");
    let mut untaken_catch = false;
    let body = match rng.below(11) {
        0 => format!("{count}; {acc} <- {acc} + ({val})"),
        1 => format!("{count}; {acc} <- i64:{}", rng.below(9)),
        2 => format!(
            "{count}; select ({val}) % i64:2 {{ i64:0 => {acc} <- {acc} + i64:1, \
             _ => {acc} <- {acc} - i64:1 }}"
        ),
        3 => {
            let (g, q) = (ctx.fresh(), ctx.fresh());
            format!("{count}; let {g} = |{q}: i64| {q} + ({val}); {acc} <- {g}({acc})")
        }
        4 => format!("{count}; {acc} <- live({level}) + ({val})"),
        5 => format!("{count}; {acc} <- {input} ~ ({val})"),
        6 => {
            let m = ctx.fresh();
            format!("{count}; let {m} = ({val}); on {m} {{ {acc} <- {acc} + {m} }}")
        }
        7 => format!("{count}; {acc} <- {acc} + {level} * i64:2"),
        _ => {
            st.untaken_on_arms += 1;
            untaken_catch = true;
            let (flg, hits, boom) = (ctx.fresh(), ctx.fresh(), ctx.fresh());
            stmts.push(format!("let {flg} = false"));
            stmts.push(format!("let mut {hits} = i64:0"));
            stmts.push(format!("let {boom} = || {{ {hits} <- i64:1; i64:99 }}"));
            ctx.push(hits, I64);
            format!(
                "{count}; select {flg} {{ \
                 true => {{ \
                   let u0 = {boom}(); \
                   let u1 = cast<i64>(\"bad\")?; \
                   let u2 = i64:1 / i64:0; \
                   let mr = &mut i64:0; \
                   *mr <- u0 + u1 + u2; \
                   {acc} <- *mr \
                 }}, \
                 false => {acc} <- {acc} + ({val}) \
                 }}"
            )
        }
    };
    let wrap_err = |expr: String, ctx: &mut GenCtx, stmts: &mut Vec<String>| {
        if !untaken_catch {
            return expr;
        }
        let errs = ctx.fresh();
        stmts.push(format!("let mut {errs} = i64:0"));
        ctx.push(errs.clone(), I64);
        format!("{{ catch(e) {errs} <- e ~ ({errs} + i64:1); {expr} }}")
    };
    let reliable = match rng.below(10) {
        0..=2 => {
            let stmt = wrap_err(format!("on {input} {{ {body} }}"), ctx, stmts);
            stmts.push(stmt);
            true
        }
        3 | 4 => {
            let (h, c) = (ctx.fresh(), ctx.fresh());
            let inner = wrap_err(format!("on {c} {{ {body} }}"), ctx, stmts);
            stmts.push(format!("let {h} = |{c}: {}| {inner}", ity.render()));
            stmts.push(format!("{h}({input})"));
            true
        }
        5 | 6 => {
            let v = ctx.fresh();
            let inner =
                wrap_err(format!("on {input} {{ {body}; ({tail}) }}"), ctx, stmts);
            stmts.push(format!("let {v} = {inner}"));
            ctx.push(v, I64);
            true
        }
        7 | 8 => {
            let p = ctx.fresh();
            let stmt = if rng.below(3) != 0 {
                let lit = types::literal(rng, ity);
                wrap_err(
                    format!("on let mut {p} = {input} {{ {p} <- {lit}; {body} }}"),
                    ctx,
                    stmts,
                )
            } else {
                wrap_err(format!("on let {p} = {input} {{ {body} }}"), ctx, stmts)
            };
            stmts.push(stmt);
            true
        }
        _ => {
            let inner = wrap_err(format!("on {input} {{ {body} }}"), ctx, stmts);
            stmts.push(format!(
                "select count({input}) % i64:2 {{ i64:0 => {inner}, \
                 _ => never() }}"
            ));
            false
        }
    };
    if reliable {
        fires_per_injection.push(n.clone())
    }
    ctx.push(n, I64);
    ctx.push(acc, I64);
}

/// A `fresh` block started over by an injected input, over the enriched
/// vocabulary: its state is new at each injection, its constants fire and
/// what it reads fires with the value that stands, and it runs live
/// between. Its count of its own event is 1 at every injection wherever
/// the block is not in an arm that sleeps.
fn fresh_block(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    inputs: &[(String, GenType)],
    stmts: &mut Vec<String>,
    st: &mut ReactiveStats,
    fires_per_injection: &mut Vec<String>,
) {
    let (input, ity) = &inputs[rng.below(inputs.len())];
    let (other, _) = &inputs[rng.below(inputs.len())];
    st.freshes += 1;
    // a catch is legal in a fresh block and refused in an on block
    let catches = std::mem::replace(&mut ctx.no_catch, false);
    let val = exprs::gen_typed(ctx, rng, &I64, 2);
    ctx.no_catch = true;
    let clocked = exprs::gen_typed(ctx, rng, &I64, 2);
    ctx.no_catch = catches;
    let i64s = ctx.vars_of(&I64);
    let level = match i64s.is_empty() {
        true => "i64:3".to_string(),
        false => i64s[rng.below(i64s.len())].to_string(),
    };
    let (n, m) = (ctx.fresh(), ctx.fresh());
    let body = match rng.below(11) {
        0 => format!("count({input}) + ({val})"),
        1 => format!("count({other}) * i64:10 + count({input})"),
        2 => format!("uniq({level}) + count({input})"),
        3 => {
            format!(
                "let mut {n} = i64:0; {n} <- {other} ~ {n} + i64:1; {n} + count({input})"
            )
        }
        4 => format!(
            "let mut {n} = i64:0; on {other} {{ {n} <- {n} + ({clocked}) }}; {n} + \
             count({input})"
        ),
        5 => format!(
            "select count({other}) % i64:2 {{ i64:0 => count({other}), _ => i64:-1 }} + \
             count({input})"
        ),
        6 => format!(
            "let {n} = fresh {other} {{ count({other}) + ({val}) }}; \
             count({input}) + i64:0 * {n}"
        ),
        7 => format!("let {m} = once({level}); {m} + count({input})"),
        8 => {
            st.rebirth_collections += 1;
            format!(
                "let {n} = array::map([i64:10, i64:20], |_| i64:42); \
                 let {m} = array::fold([i64:10, i64:20], i64:0, |_, _| i64:99); \
                 array::len({n}) + {m} + count({input})"
            )
        }
        9 => {
            st.rebirth_collections += 1;
            format!(
                "let {n} = array::map([i64:1, i64:2], |e| {{ \
                   let mut s: i64 = never(); \
                   s <- select count({other}) {{ i64:1 => e + i64:7, _ => never() }}; \
                   any({input} ~ s, {input} ~ e) \
                 }}); \
                 array::fold({n}, i64:0, |acc, v| acc + v)"
            )
        }
        _ => {
            st.rebirth_collections += 1;
            format!(
                "let {n}: &mut i64 = &mut never(); \
                 *{n} <- select count({other}) {{ i64:1 => i64:88, _ => never() }}; \
                 any({input} ~ *{n}, {input} ~ i64:-1)"
            )
        }
    };
    let v = ctx.fresh();
    let reliable = match rng.below(12) {
        0..=4 => {
            stmts.push(format!("let {v} = fresh {input} {{ {body} }}"));
            !matches!(body.as_str(), b if b.starts_with("uniq") || b.starts_with("let"))
        }
        5 | 6 | 7 => {
            let p = ctx.fresh();
            if rng.below(3) != 0 {
                let lit = types::literal(rng, ity);
                stmts.push(format!(
                    "let {v} = fresh let mut {p} = {input} {{ {p} <- {lit}; {body} }}"
                ));
            } else {
                stmts.push(format!("let {v} = fresh let {p} = {input} {{ {body} }}"));
            }
            false
        }
        8 | 9 => {
            // `fresh let` latching across bottom triggers and select-arm sleep/wake.
            let p = ctx.fresh();
            let trig = ctx.fresh();
            let gate = ctx.fresh();
            stmts.push(format!(
                "let {trig} = select count({input}) % i64:3 {{ i64:0 => never(), _ => count({input}) }}"
            ));
            stmts.push(format!("let {gate} = uniq(count({input}) % i64:2)"));
            stmts.push(format!(
                "let {v} = select {gate} {{ i64:0 => fresh let {p} = {trig} {{ {p} + {{ {body} }} }}, _ => i64:0 }}"
            ));
            false
        }
        _ => {
            let t = ctx.fresh();
            stmts.push(format!(
                "let {v} = select uniq(count({input}) % i64:2) {{ {t} if {t} == i64:0 => \
                 fresh {t} {{ {body} }}, _ => never() }}"
            ));
            false
        }
    };
    if reliable {
        fires_per_injection.push(v.clone())
    }
    ctx.push(v, I64);
}

/// Guarded `select` arm whose arm-local `let mut` receives `<-` writes while the
/// scrutinee is quiet (both flag-guard and bind-reading guard shapes).
fn guarded_bind_write(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    inputs: &[(String, GenType)],
    stmts: &mut Vec<String>,
    st: &mut ReactiveStats,
) {
    let (input, ity) = &inputs[rng.below(inputs.len())];
    st.guarded_writes += 1;
    let (flag, s, out, acc) = (ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh());
    let src = match ity {
        GenType::Num(NumTy::I64) => input.clone(),
        _ => format!("(count({input}) - i64:2) * i64:3"),
    };
    stmts.push(format!("let {flag} = true"));
    stmts.push(format!("let mut {s} = i64:10"));
    if rng.below(3) == 0 {
        stmts.push(format!(
            "{s} <- select (count({input}) % i64:3) {{ i64:0 => i64:20, _ => never() }}"
        ));
    }
    let guard = if rng.below(2) == 0 { flag.clone() } else { "x > i64:0".to_string() };
    if rng.below(3) == 0 {
        // Sequential guard writes: multiple guarded arms writing to a shared target
        // in guard blocks before matching.
        let glog = ctx.fresh();
        stmts.push(format!("let mut {glog} = i64:0"));
        stmts.push(format!(
            "let {out} = select {s} {{ \
               x if {{ {glog} <- x + i64:1; x > i64:15 }} => {{ let mut w = x; w <- {src}; w + {glog} }}, \
               x if {{ {glog} <- x + i64:2; {guard} }} => {{ let mut w = x; w <- {src}; w + {glog} + i64:1 }}, \
               _ => i64:-999 \
             }}"
        ));
    } else {
        stmts.push(format!(
            "let {out} = select {s} {{ \
               x if {guard} => {{ let mut w = x; w <- {src}; w + i64:1 }}, \
               _ => i64:-999 \
             }}"
        ));
    }
    stmts.push(format!("let mut {acc} = i64:0"));
    stmts.push(format!("{acc} <- {out} ~ ({acc} * i64:31 + {out})"));
    ctx.push(acc, I64);
}

/// `seq`/`seqq` rebirth around constant-callback `array::map`/`array::fold`
/// and chainless `&mut never()` cells across multiple trigger epochs.
fn rebirth_seq(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    inputs: &[(String, GenType)],
    stmts: &mut Vec<String>,
    st: &mut ReactiveStats,
) {
    let (input, _) = &inputs[rng.below(inputs.len())];
    st.rebirth_collections += 1;
    let kw = if chance(rng, 0.5) { "seq" } else { "seqq" };
    let (ep, m, cnt, last) = (ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh());
    stmts.push(format!("let {ep} = count({input})"));
    match rng.below(4) {
        0 => {
            let (xs, init0) = (ctx.fresh(), ctx.fresh());
            stmts.push(format!("let {xs} = [i64:10, i64:20]"));
            stmts.push(format!("let {init0} = i64:0"));
            stmts.push(format!(
                "let {m} = {kw} {input} {{ \
                   let a = (array::map(live({xs}), |_| i64:42), array::fold(live({xs}), live({init0}), |_, _| i64:99)); \
                   let b = array::map(live({xs}), |_| {{ \
                     let mut s = i64:0; \
                     s <- select live({ep}) {{ i64:999 => i64:1, _ => never() }}; \
                     i64:42 \
                   }}); \
                   array::len(a.0) + a.1 + array::len(b) \
                 }}"
            ));
        }
        1 => {
            stmts.push(format!(
                "let {m} = {kw} {input} {{ \
                   let r: &mut i64 = &mut never(); \
                   let w = select live({ep}) {{ \
                     i64:1 => {{ *r <- i64:88; i64:1 }}, \
                     _ => i64:1 \
                   }}; \
                   any(w ~ *r, w ~ i64:-1) \
                 }}"
            ));
        }
        2 => {
            // `fresh` nested inside `seq`/`seqq` rebirth.
            stmts.push(format!(
                "let {m} = {kw} {input} {{ \
                   let q = fresh live({ep}) {{ count({ep}) + {ep} }}; \
                   q + i64:1 \
                 }}"
            ));
        }
        _ => {
            // `Bind` rebirth with quiet `live(x)` and escaped `&s` reader (exercises
            // `GRAPHIX_QUIET=audit` across `seq`/`seqq` rebirth).
            let held = ctx.fresh();
            stmts.push(format!("let mut {held}: [&i64, null] = null"));
            stmts.push(format!(
                "let {m} = {kw} {input} {{ \
                   let mut s: i64 = never(); \
                   {held} <- &s; \
                   select live({ep}) {{ i64:1 => {{ s <- i64:77; i64:1 }}, _ => i64:0 }}; \
                   any(live({ep}) ~ live(s), live({ep}) ~ i64:-2) \
                 }}"
            ));
            let peek = ctx.fresh();
            stmts.push(format!(
                "let {peek} = select {held} {{ null as _ => i64:0, r => any(*r, i64:-3) }}"
            ));
            ctx.push(peek, I64);
        }
    }
    stmts.push(format!("let {cnt} = count({m})"));
    stmts.push(format!("let mut {last} = i64:0"));
    stmts.push(format!("{last} <- {m}"));
    ctx.push(cnt, I64);
    ctx.push(last, I64);
}

/// Additional reactive stress shapes: parameterized `Abstract<'a>` map keys
/// with custom `Cast`/`Eq`/`Ord` mutated via `&mut`, `[bool, Error<`Bad>]`
/// streams under `?` and `$`, and keyed `map::fold` with direct self-calls.
fn reactive_stress(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    inputs: &[(String, GenType)],
    stmts: &mut Vec<String>,
    st: &mut ReactiveStats,
) {
    let (input, _) = &inputs[rng.below(inputs.len())];
    let ep = ctx.fresh();
    stmts.push(format!("let {ep} = count({input})"));
    match rng.below(3) {
        0 => {
            st.abstract_maps += 1;
            let bx = format_compact!("Bx{}", ctx.fresh());
            let (m, rm, m2, fsum, fnd, cast_v, res) = (
                ctx.fresh(),
                ctx.fresh(),
                ctx.fresh(),
                ctx.fresh(),
                ctx.fresh(),
                ctx.fresh(),
                ctx.fresh(),
            );
            stmts.push(format!("type {bx}<'a: Ordered> = Abstract<'a>"));
            stmts.push(format!(
                "impl Cast for {bx}<i64> {{ let to_value = |b: {bx}<i64>| b.0 + i64:10 }}"
            ));
            stmts.push(format!("impl Cast for {bx}<string> {{}}"));
            stmts.push(format!(
                "impl<'a: Ordered> Eq for {bx}<'a> {{ let eq = |a, b| a.0 == b.0 }}"
            ));
            stmts.push(format!(
                "impl<'a: Ordered> Ord for {bx}<'a> {{ let cmp = |a, b| select a.0 > b.0 {{ \
                 true => `Less, \
                 false => select a.0 == b.0 {{ true => `Equal, false => `Greater }} }} }}"
            ));
            stmts.push(format!(
                "let mut {m}: Map<{bx}<i64>, i64> = {{{bx}(i64:1) => i64:10, {bx}(i64:2) => i64:20}}"
            ));
            stmts.push(format!("let {rm} = &mut {m}"));
            stmts.push(format!(
                "*{rm} <- {input} ~ select ({ep} % i64:2) {{ \
                 i64:0 => map::insert(*{rm}, {bx}({ep} + i64:2), {ep}), \
                 _ => map::remove(*{rm}, {bx}(i64:1)) \
                 }}"
            ));
            stmts.push(format!("let {m2} = map::map({m}, |v| v + i64:1)"));
            stmts.push(format!("let {fsum} = map::fold({m2}, i64:0, |acc, v| acc + v)"));
            stmts.push(format!(
                "let {fnd} = select map::find({m2}, |v| v > i64:5) {{ null as _ => i64:0, v => v }}"
            ));
            stmts.push(format!(
                "let {cast_v} = {{ let a: Any = {bx}({ep}); str::len(cast<{bx}<string>>(a)$.0) }}"
            ));
            stmts.push(format!("let {res} = {fsum} + {fnd} + {cast_v}"));
            ctx.push(res, I64);
        }
        1 => {
            st.bool_err_streams += 1;
            let (chk, bd, caught, bq, acc, acc2, res) = (
                ctx.fresh(),
                ctx.fresh(),
                ctx.fresh(),
                ctx.fresh(),
                ctx.fresh(),
                ctx.fresh(),
                ctx.fresh(),
            );
            stmts.push(format!(
                "let {chk} = |x: i64| -> [bool, Error<`Bad(i64)>] select (x % i64:3) {{ \
                 i64:0 => error(`Bad(x)), i64:1 => true, _ => false }}"
            ));
            stmts.push(format!(
                "let {bd} = select {chk}({ep})$ {{ true => i64:1, false => i64:0 }}"
            ));
            stmts.push(format!("let mut {caught} = i64:0"));
            stmts.push(format!(
                "let {bq} = {{ \
                   catch(e) {caught} <- e ~ ({caught} + i64:1); \
                   select {chk}({ep})? {{ true => i64:10, false => i64:20 }} \
                 }}"
            ));
            stmts.push(format!("let mut {acc} = i64:0"));
            stmts.push(format!("{acc} <- {bd} ~ ({acc} + {bd})"));
            stmts.push(format!("let mut {acc2} = i64:0"));
            stmts.push(format!("{acc2} <- {bq} ~ ({acc2} + {bq})"));
            stmts.push(format!("let {res} = {acc} + {acc2} + {caught}"));
            ctx.push(res, I64);
        }
        _ => {
            st.fold_self_maps += 1;
            let mt = format_compact!("Mt{}", ctx.fresh());
            let (walk, tree, res) = (ctx.fresh(), ctx.fresh(), ctx.fresh());
            stmts.push(format!("type {mt} = [`Leaf(i64), `Node(Map<string, {mt}>)]"));
            stmts.push(format!(
                "let rec {walk} = |t: {mt}| -> i64 select t {{ \
                 `Leaf(x) => x, \
                 `Node(m) => map::fold(m, i64:0, |acc, v| acc + {walk}(v)) \
                 }}"
            ));
            stmts.push(format!(
                "let mut {tree}: {mt} = `Node({{\"a\" => `Leaf(i64:1), \"b\" => `Leaf(i64:2)}})"
            ));
            stmts.push(format!(
                "{tree} <- select ({ep} % i64:3) {{ \
                 i64:0 => `Node({{\"a\" => `Leaf({ep}), \"c\" => `Node({{\"d\" => `Leaf(i64:3)}})}}), \
                 i64:1 => `Node({{\"b\" => `Leaf({ep} + i64:5)}}), \
                 _ => `Node({{\"a\" => `Leaf(i64:2), \"b\" => `Leaf({ep}), \"e\" => `Leaf(i64:9)}}) \
                 }}"
            ));
            stmts.push(format!("let {res} = {walk}({tree})"));
            ctx.push(res, I64);
        }
    }
}

/// A toggling node-walked select: the scrutinee is an injected input's
/// parity, so epochs flip which arm is live, and the `once(...)` arm, a
/// Sync builtin, keeps the select on the node-walk; at each wake it resumes,
/// its latch kept, and re-emits its standing value. The live arm's builtin
/// variant carries a per-epoch bottoming arg.
fn slept_arm(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    inputs: &[(String, GenType)],
    stmts: &mut Vec<String>,
    st: &mut ReactiveStats,
) {
    let Some((input, _)) = inputs.iter().find(|(_, t)| *t == I64) else {
        return;
    };
    st.slept_arms += 1;
    // the live arm: a locally-defined lambda call, a sync builtin over a
    // bottoming arg, or a mix through the enriched vocabulary
    let live_arm = match rng.below(3) {
        0 => {
            let h = ctx.fresh();
            let x = ctx.fresh();
            let body = exprs::gen_typed(ctx, rng, &I64, 1);
            // half the time a labeled scale whose default is the input
            // itself or a literal, and the call supplies or omits it
            if chance(rng, 0.5) {
                st.labeled_calls += 1;
                let k = ctx.fresh();
                let default = match rng.below(2) {
                    0 => input.clone(),
                    _ => format!("i64:{}", 1 + rng.below(4)),
                };
                stmts.push(format!(
                    "let {h} = |#{k}: i64 = {default}, {x}: i64| -> i64 \
                     {{ let y = {x} * {k}; y + ({body}) }}"
                ));
                match chance(rng, 0.5) {
                    true => format!("{h}(#{k}: i64:{}, {input})", 1 + rng.below(4)),
                    false => format!("{h}({input})"),
                }
            } else {
                stmts.push(format!(
                    "let {h} = |{x}: i64| -> i64 {{ let y = {x} * i64:2; y + ({body}) }}"
                ));
                format!("{h}({input})")
            }
        }
        1 => format!(
            "array::len(array::window(#n: i64:{}, [{input}], i64:100 / ({input} % i64:3)))",
            1 + rng.below(3)
        ),
        _ => {
            let v = exprs::gen_typed(ctx, rng, &I64, 2);
            format!("({v}) + {input}")
        }
    };
    let s = ctx.fresh();
    stmts.push(format!(
        "let {s} = select ({input} % i64:2) {{ i64:0 => {live_arm}, _ => once({input}) }}"
    ));
    // not pushed into `fires_per_injection`: the select fires only on its live arm's epochs
    ctx.push(s, I64);
}

/// A toggling select whose arm 0 lets a value out to a reader that never
/// sleeps: a closure over a callee's formal, or a reference to an arm
/// `let`, held by `once`. The value follows a state written only on the
/// epochs arm 0 sleeps through, so each wake re-stands it moved, a new
/// value and no fire for the reader outside
/// (`design/bind_driven_bodies.md`, the moved mark), read bare, under an
/// operator or by a guard, and counted. Two shapes follow a count
/// of the input's fires instead: an arm slept late ([`late_slept_arm`])
/// and a `let` stood again ([`stood_again`]).
fn escaped_arm(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    inputs: &[(String, GenType)],
    stmts: &mut Vec<String>,
    st: &mut ReactiveStats,
) {
    let Some((input, _)) = inputs.iter().find(|(_, t)| *t == I64) else {
        return;
    };
    st.escaped_arms += 1;
    let (d, g, h, s, c) =
        (ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh());
    stmts.push(format!("let mut {d} = i64:0"));
    let shape = rng.below(6);
    if shape < 4 {
        stmts.push(format!(
            "{d} <- select ({input} % i64:2) {{ i64:1 => {input}, _ => never() }}"
        ));
    }
    let read = match shape {
        0 => {
            let (mk, x, y) = (ctx.fresh(), ctx.fresh(), ctx.fresh());
            let body = match rng.below(4) {
                0 => x.clone(),
                1 => format!("{x} + {y}"),
                2 => format!("#[native] select {x} {{ i64:0 => {y}, v => v * i64:2 }}"),
                _ => {
                    let native = if chance(rng, 0.5) { "#[native] " } else { "" };
                    let guard = match chance(rng, 0.5) {
                        true => "v % i64:3 == i64:0",
                        false => "{ let w = v; w % i64:3 == i64:0 }",
                    };
                    format!(
                        "{native}select {x} {{ v if {guard} => v + {y}, v => v * i64:2 }}"
                    )
                }
            };
            stmts.push(format!("let {mk} = |{x}: i64| |{y}: i64| {body}"));
            stmts.push(format!(
                "let {g} = select ({input} % i64:2) \
                 {{ i64:0 => {mk}({d}), _ => {mk}({d} + i64:100) }}"
            ));
            format!("{h}(i64:1)")
        }
        1 => {
            let z = ctx.fresh();
            stmts.push(format!(
                "let {g} = select ({input} % i64:2) {{ \
                 i64:0 => {{ let {z} = {d} * i64:3; &{z} }}, \
                 _ => {{ let {z} = {d} + i64:100; &{z} }} }}"
            ));
            format!("*{h}")
        }
        2 => {
            let z = ctx.fresh();
            let value = moved_in_a_kernel(ctx, rng, &d);
            stmts.push(format!(
                "let {g} = select ({input} % i64:2) {{ \
                 i64:0 => {{ let {z} = {value}; &{z} }}, \
                 _ => {{ let {z} = {d} + i64:100; &{z} }} }}"
            ));
            format!("*{h}")
        }
        3 => {
            let z = ctx.fresh();
            stmts.push(format!(
                "let {g} = select ({input} % i64:2) {{ \
                 i64:0 => {{ let {z} = array::map([{d}, {d}], |e| e + i64:1); &{z} }}, \
                 _ => {{ let {z} = [{d}]; &{z} }} }}"
            ));
            format!("array::len(*{h}) + array::fold(*{h}, i64:0, |a, e| a + e)")
        }
        4 => {
            late_slept_arm(ctx, input, &d, &g, stmts);
            format!("*{h}")
        }
        _ => {
            stood_again(ctx, input, &d, &g, stmts);
            format!("*{h}")
        }
    };
    stmts.push(format!("let {h} = once({g})"));
    match chance(rng, 0.5) {
        true => stmts.push(format!("let {s} = {read}")),
        false => stmts.push(format!("let {s} = ({read}) + i64:0")),
    }
    stmts.push(format!("let {c} = count({s})"));
    ctx.push(s, I64);
    ctx.push(c, I64);
}

/// `k`, the count of `input`'s fires, with `d` written when it is 1 of
/// every 4.
fn fires_counted(
    ctx: &mut GenCtx,
    input: &str,
    d: &str,
    stmts: &mut Vec<String>,
) -> String {
    let k = ctx.fresh();
    stmts.push(format!("let mut {k} = i64:0"));
    stmts.push(format!("{k} <- {input} ~ {k} + i64:1"));
    stmts.push(format!("{d} <- select ({k} % i64:4) {{ i64:1 => {k}, _ => never() }}"));
    k
}

/// `g`, a select whose arm with nothing to pause holds a select over the
/// same count: the outer arm is deselected on the fire `d` is written,
/// and entered again on the next, which is slept only then and in which
/// the inner select leaves the arm whose `let` got out. That arm wakes a
/// fire later, having slept since the outer arm stopped running.
fn late_slept_arm(
    ctx: &mut GenCtx,
    input: &str,
    d: &str,
    g: &str,
    stmts: &mut Vec<String>,
) {
    let k = fires_counted(ctx, input, d, stmts);
    let z = ctx.fresh();
    stmts.push(format!(
        "let {g} = select ({k} % i64:4) {{ \
         i64:1 => {{ let {z} = {d} + i64:100; &{z} }}, \
         _ => select ({k} % i64:4) {{ \
         i64:2 => {{ let {z} = {d} + i64:200; &{z} }}, \
         _ => {{ let {z} = {d} * i64:3; &{z} }} }} }}"
    ));
}

/// `g`, a select whose arm 0 holds a `let` and a select over the same
/// count reading it: the arm wakes on the fire after `d` is written,
/// standing the `let` moved while the inner arm whose `let` got out
/// sleeps, and wakes again two fires later, standing it as it is in the
/// cycle the inner arm wakes.
fn stood_again(ctx: &mut GenCtx, input: &str, d: &str, g: &str, stmts: &mut Vec<String>) {
    let k = fires_counted(ctx, input, d, stmts);
    let (w, n, u) = (ctx.fresh(), ctx.fresh(), ctx.fresh());
    stmts.push(format!(
        "let {g} = select ({k} % i64:2) {{ \
         i64:0 => {{ let {w} = {d} * i64:3; let {n} = count({k}); \
         select ({k} % i64:4) {{ \
         i64:0 => {{ let {u} = {w} + i64:1; &{u} }}, \
         _ => {{ let {u} = {w} + i64:100; &{u} }} }} }}, \
         _ => {{ let {u} = {d} + i64:500; &{u} }} }}"
    ));
}

/// A value the woken arm computes from `d` where a kernel's result follows
/// more than the join of its operands: a guard over a select that stands
/// still, the spine of a tail loop, a loop whose callback reads no
/// element. Asserted native half the time.
fn moved_in_a_kernel(ctx: &mut GenCtx, rng: &mut Rng, d: &str) -> String {
    let value = match rng.below(5) {
        0 => format!("select i64:0 {{ q if {d} > i64:2 => q + i64:10, _ => i64:20 }}"),
        1 => {
            let go = ctx.fresh();
            format!(
                "{{ let rec {go} = |i: i64, a: i64| -> i64 \
                 select i {{ q if q <= i64:0 => a, _ => {go}(i - i64:1, a + i64:1) }}; \
                 {go}({d} % i64:7, i64:0) }}"
            )
        }
        2 => format!("array::len(array::map([{d}, i64:7], |e| i64:1))"),
        3 => format!(
            "array::fold([i64:1, i64:2, i64:3], i64:0, \
             |a, e| a + select e {{ q if q > {d} => i64:1, _ => i64:0 }})"
        ),
        _ => format!("array::fold([{d}, i64:7], i64:0, |a, e| a + i64:1)"),
    };
    match chance(rng, 0.5) {
        true => format!("#[native] {value}"),
        false => value,
    }
}

/// A clock `k` that `input` restarts at 0 and that then counts itself up
/// to `n`, a cycle a step.
fn burst_clock(k: &str, input: &str, n: i64) -> [String; 2] {
    [
        format!("let mut {k} = {input} ~ i64:0"),
        format!("{k} <- select {k} {{ s if s < i64:{n} => s + i64:1, _ => never() }}"),
    ]
}

/// Dynamic-module lifecycle templates driven by an injected `i64`:
/// hot reloads (with saved-function retirement, constant-arg walk-pruning
/// calls before/after/in-map, failed-reload rollback, private abstract
/// types changing representation + core impls, `sig`-declared trait and
/// abstract-type impls, load-private undeclared impls via host helpers,
/// and host-factory closures), dynamic modules in growing/shrinking
/// `array::map` slots (concurrent live instances + deletion without
/// replacement), and nested dynamic modules.
fn dyn_reload(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    inputs: &[(String, GenType)],
    stmts: &mut Vec<String>,
    stats: &mut ReactiveStats,
    ndyn: &mut usize,
) {
    let Some((iname, _)) = inputs.iter().find(|(_, t)| *t == I64) else {
        return;
    };
    stats.dyn_reload = true;
    let id = *ndyn;
    *ndyn += 1;
    match rng.below(10) {
        0..=5 => dyn_reload_module(ctx, rng, iname, stmts, id),
        6..=7 => dyn_slot_delete(ctx, rng, iname, stmts, id),
        _ => dyn_nested_reload(ctx, rng, iname, stmts, id),
    }
}

/// Fold a possibly-bottom `i64` stream `expr` into a non-bottom `i64`
/// accumulator pushed into `ctx`, recording every fire for exact trace
/// comparison.
fn fold_opt_i64(ctx: &mut GenCtx, stmts: &mut Vec<String>, expr: &str) {
    let v = ctx.fresh();
    let acc = ctx.fresh();
    stmts.push(format!("let {v} = {expr}"));
    stmts.push(format!("let mut {acc} = i64:0"));
    stmts.push(format!("{acc} <- {v} ~ ({acc} * i64:31 + {v})"));
    ctx.push(acc, I64);
}

/// Hot-reloading top-level dynamic module exercising whole-load retirement,
/// walk-pruned constant-arg teardown, rollback, private/sig abstract types,
/// sig-declared vs load-private impls, and host-factory closures.
fn dyn_reload_module(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    iname: &str,
    stmts: &mut Vec<String>,
    id: usize,
) {
    let dname = format!("dr{id}");
    let ep = ctx.fresh();
    stmts.push(format!("let {ep} = count({iname})"));
    let lim = ctx.fresh();
    let lim_val = 2 + rng.below(9) as i64;
    stmts.push(format!("let {lim} = i64:{lim_val}"));

    let with_traits = chance(rng, 0.65);
    let with_shared_abs = with_traits && chance(rng, 0.6);
    let with_fail = chance(rng, 0.45);
    let with_before_call = chance(rng, 0.7);

    let tr = format!("Tr{id}");
    let ph = format!("Ph{id}");
    let inner_tr = ctx.fresh();
    let app_tr = ctx.fresh();
    let mk_tr = ctx.fresh();
    let call_ph = ctx.fresh();
    if with_traits {
        stmts.push(format!("trait {tr} {{ val m: fn(self) -> i64 }}"));
        stmts.push(format!("let {inner_tr} = |x: {tr}| {tr}::m(x)"));
        stmts.push(format!("let {app_tr} = |x: {tr}| {inner_tr}(x) + i64:5"));
        stmts.push(format!("let {mk_tr} = |x: {tr}| |u: i64| {tr}::m(x) + u"));
        stmts.push(format!("trait {ph} {{ val h: fn(self) -> i64 }}"));
        stmts.push(format!("let {call_ph} = |x: {ph}| {ph}::h(x)"));
    }

    let saved = ctx.fresh();
    stmts.push(format!("let mut {saved}: fn(x: i64) -> i64 = never()"));
    if with_before_call {
        let c = 3 + rng.below(7) as i64;
        fold_opt_i64(ctx, stmts, &format!("{saved}(i64:{c})"));
    }

    let mut inner = ctx.clone();
    inner.truncate(0);
    inner.codecs = false;
    inner.push_foreign(lim.clone(), I64);

    let gen_scalar_body = |inner: &mut GenCtx, rng: &mut Rng| {
        let p = inner.fresh();
        let m = inner.mark();
        inner.push(p.clone(), I64);
        let b = exprs::gen_typed(inner, rng, &I64, 1);
        inner.truncate(m);
        (p, b)
    };

    let shared_decl_sig = if with_shared_abs {
        "type Shared; impl Eq for Shared; impl Display for Shared; val mk_s: fn(x: i64) -> Shared; "
    } else {
        ""
    };
    let shared_body = |tag: &str, eq_expr: &str| -> String {
        if with_shared_abs {
            format!(
                "type Shared = Abstract<i64>; \
                 impl Eq for Shared {{ let eq = |a, b| {eq_expr} }}; \
                 impl Display for Shared {{ let fmt = |c| \"{tag}:[c.0]\" }}; \
                 let mk_s = |x: i64| Shared(x); "
            )
        } else {
            String::new()
        }
    };

    let mut srcs: Vec<String> = Vec::new();
    // Source 0: private Abstract<i64> + Eq/Display/Ord + optional sig impl + private impl + host-factory closure
    {
        let (p, body) = gen_scalar_body(&mut inner, rng);
        let trait_part = if with_traits {
            format!(
                "impl {tr} for i64 {{ let m = |c: i64| c + {lim} }}; \
                 type PrivP = Abstract<i64>; \
                 impl {ph} for PrivP {{ let h = |z: PrivP| z.0 * i64:2 + {lim} }}; \
                 let mkc = {mk_tr}(i64:1); "
            )
        } else {
            String::new()
        };
        let extra = if with_traits {
            format!("+ {call_ph}(PrivP({p})) + mkc({p})")
        } else {
            String::new()
        };
        let s = format!(
            "{sb}{trait_part}\
             type PrivC = Abstract<i64>; \
             impl Eq for PrivC {{ let eq = |a, b| a.0 == b.0 }}; \
             impl Display for PrivC {{ let fmt = |c| \"A<[c.0]>\" }}; \
             impl Ord for PrivC {{ let cmp = |a, b| select a.0 < b.0 {{ \
                 true => `Greater, \
                 false => select a.0 == b.0 {{ true => `Equal, false => `Less }} \
             }} }}; \
             let f = |{p}: i64| -> i64 str::len(\"[PrivC({p} + {lim})]\") \
                 + array::len(array::sort([PrivC({p}), PrivC({p} + i64:1)])) \
                 {extra} + ({body})",
            sb = shared_body("v1", "true"),
        );
        srcs.push(super::raw_string(&s));
    }
    // Source 1: same private abstract name `PrivC` with a DIFFERENT representation (string) + live statements
    {
        let (p, body) = gen_scalar_body(&mut inner, rng);
        let trait_part = if with_traits {
            format!("impl {tr} for i64 {{ let m = |c: i64| c * i64:3 + {lim} }}; ")
        } else {
            String::new()
        };
        let k = 1 + rng.below(5) as i64;
        let s = format!(
            "{sb}{trait_part}\
             type PrivC = Abstract<string>; \
             impl Eq for PrivC {{ let eq = |a, b| false }}; \
             impl Display for PrivC {{ let fmt = |c| \"B<[c.0]>\" }}; \
             let f = |{p}: i64| -> i64 select PrivC(\"q\") == PrivC(\"q\") {{ \
                 true => i64:0, \
                 false => {{ let pv = \"x\"; str::len(\"[PrivC(pv)]\") + ({body}) }} \
             }}; \
             let q = f(i64:{k}) * i64:5; \
             let z = array::len([q, q + i64:1, f(i64:{k} + i64:2)]); \
             let w = q + z",
            sb = shared_body("v2", "a.0 == b.0"),
        );
        srcs.push(super::raw_string(&s));
    }
    // Source 2: host-factory closure or outside generic returned directly as `val f`
    {
        let trait_part = if with_traits {
            format!(
                "impl {tr} for i64 {{ let m = |c: i64| c + {lim} * i64:4 }}; \
                 let f = {mk_tr}(i64:2)"
            )
        } else {
            let (p, body) = gen_scalar_body(&mut inner, rng);
            format!("let f = |{p}: i64| -> i64 ({body}) + {lim}")
        };
        let s = format!("{}{trait_part}", shared_body("v3", "a.0 != b.0"));
        srcs.push(super::raw_string(&s));
    }
    // Optional Source 3: failed reload (tests put_back / Rollback keeping live load & saved fn running)
    if with_fail {
        let bad = match rng.below(3) {
            0 => "let f = |x: i64| (x +",
            1 => "let f = |x: i64| nope_missing(x)",
            _ => "let other = i64:1",
        };
        srcs.push(super::raw_string(bad));
    }

    let n_srcs = srcs.len();
    let srcs_name = ctx.fresh();
    stmts.push(format!("let {srcs_name} = [{}]", srcs.join(", ")));

    let mut imports = format!("{} use super::{lim};", super::BODY_PACKAGES);
    if with_traits {
        imports.push_str(&format!(
            " use super::{{{tr}, {app_tr}, {mk_tr}, {ph}, {call_ph}}};"
        ));
    }
    let trait_sig =
        if with_traits { format!("impl {tr} for i64; ") } else { String::new() };
    let sig = format!("{trait_sig}{shared_decl_sig}val f: fn(x: i64) -> i64");
    let status = ctx.fresh();
    stmts.push(super::dynamic_module(
        &status,
        &dname,
        &imports,
        &sig,
        &format!("{srcs_name}[({ep} - i64:1) % i64:{n_srcs}]$"),
    ));

    // Save `d::f` only on some epochs so later reloads retire `saved` and
    // leave it retired across subsequent epochs before rebinding.
    stmts.push(format!(
        "{saved} <- select ({ep} % i64:3) {{ \
         i64:1 => {ep} ~ {dname}::f, \
         _ => never() \
         }}"
    ));

    // Call through the module (follows reloads)
    let arg = exprs::gen_typed(ctx, rng, &I64, 1);
    let v = ctx.fresh();
    stmts.push(super::dynamic_module_use(
        &v,
        &status,
        "i64:-1",
        &format!("{dname}::f({arg})"),
    ));
    ctx.push(v, I64);

    // Standing constant-arg call AFTER module, live-arg call, constant-array map,
    // and late-spawned slot calling `saved` after retirement.
    fold_opt_i64(ctx, stmts, &format!("{saved}(i64:9)"));
    fold_opt_i64(ctx, stmts, &format!("{saved}({iname})"));
    let map_w = ctx.fresh();
    stmts.push(format!("let {map_w} = array::map([i64:1, i64:2], |e| {saved}(e))"));
    fold_opt_i64(ctx, stmts, &format!("array::fold({map_w}, i64:0, |a, e| a + e)"));

    let late_xs = ctx.fresh();
    stmts.push(format!("let mut {late_xs}: Array<i64> = never()"));
    stmts.push(format!(
        "{late_xs} <- select ({ep} % i64:2) {{ i64:0 => [i64:3], _ => [] }}"
    ));
    let late_w = ctx.fresh();
    stmts.push(format!("let {late_w} = array::map({late_xs}, |e| {saved}(e + {iname}))"));
    fold_opt_i64(ctx, stmts, &format!("array::fold({late_w}, i64:0, |a, e| a + e)"));

    if with_traits {
        // Constant-arg call through a host wrapper to a `sig`-declared impl
        fold_opt_i64(ctx, stmts, &format!("{app_tr}(i64:5)"));
    }
    if with_shared_abs {
        // Hold load 1's `Shared` value across reloads and compare/display it
        // with the current load's `sig`-declared `Eq` and `Display` impls.
        let held_s = ctx.fresh();
        stmts.push(format!("let mut {held_s}: {dname}::Shared = never()"));
        stmts.push(format!(
            "{held_s} <- select {ep} {{ i64:1 => {ep} ~ {dname}::mk_s(i64:1), _ => never() }}"
        ));
        fold_opt_i64(
            ctx,
            stmts,
            &format!(
                "select {held_s} == {dname}::mk_s(i64:2) {{ \
                 true => str::len(\"[{held_s}]\") + i64:100, \
                 false => str::len(\"[{held_s}]\") \
                 }}"
            ),
        );
    }
}

/// Dynamic module inside a function mapped over a growing/shrinking
/// `array::map`: exercises concurrent live instances sharing `scope.lexical`
/// (with distinct imports) and full dynamic module deletion without replacement.
fn dyn_slot_delete(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    iname: &str,
    stmts: &mut Vec<String>,
    id: usize,
) {
    let ep = ctx.fresh();
    stmts.push(format!("let {ep} = count({iname})"));
    let xs = ctx.fresh();
    stmts.push(format!("let mut {xs}: Array<i64> = [i64:0]"));
    stmts.push(format!(
        "{xs} <- select ({ep} % i64:4) {{ \
         i64:1 => [i64:0, i64:1], \
         i64:2 => [i64:1], \
         i64:3 => [], \
         _ => [i64:0] \
         }}"
    ));
    let mk = ctx.fresh();
    let dname = format!("ds{id}");
    let c0 = 2 + rng.below(5) as i64;
    let c1 = 3 + rng.below(5) as i64;
    stmts.push(format!(
        "let {mk} = |i: i64| {{ \
         let oi = once(i); \
         let st = mod {dname} dynamic {{ \
           sig {{ use core; use str; use array; val f: fn(x: i64) -> i64 }}; \
           source select oi {{ \
             k@ i64:0 => k ~ r#\"use str::len; \
               type C = Abstract<i64>; \
               let f = |x: i64| len(\"abc\") + C(x).0 * i64:{c0}\"#, \
             k => k ~ r#\"use array::len; \
               let f = |x: i64| len([i64:1, i64:2]) + x * i64:{c1}\"# \
           }} \
         }}; \
         {dname}::f \
         }}"
    ));
    let slots = ctx.fresh();
    stmts.push(format!("let {slots} = array::map({xs}, |i| {mk}(i))"));
    let saved = ctx.fresh();
    stmts.push(format!("let mut {saved}: fn(x: i64) -> i64 = never()"));
    stmts.push(format!(
        "{saved} <- select ({ep} % i64:4) {{ \
         i64:1 => {ep} ~ select {slots} {{ [f0, ..] => f0, [] => never() }}, \
         _ => never() \
         }}"
    ));
    fold_opt_i64(ctx, stmts, &format!("{saved}(i64:5)"));
    fold_opt_i64(ctx, stmts, &format!("{saved}({iname})"));
    let n_slots = ctx.fresh();
    stmts.push(format!("let {n_slots} = array::len({slots})"));
    ctx.push(n_slots, I64);
}

/// Outer dynamic module declaring a nested dynamic module: exercises inner
/// reloads while the outer load lives, outer reloads retiring both loads,
/// and outer rollback leaving both loads running.
fn dyn_nested_reload(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    iname: &str,
    stmts: &mut Vec<String>,
    id: usize,
) {
    let ep = ctx.fresh();
    stmts.push(format!("let {ep} = count({iname})"));
    let dname = format!("dn{id}");
    let k0 = 2 + rng.below(5) as i64;
    let k1 = 10 + rng.below(9) as i64;
    let outer0 = format!(
        "let isrcs = [\
           r\"type C = Abstract<i64>; impl Eq for C {{ let eq = |a, b| a.0 == b.0 }}; \
              let g = |x: i64| select C(x) == C(x) {{ true => x + i64:{k0}, false => i64:0 }}\", \
           r\"let g = |x: i64| x * i64:{k1}\"\
         ]; \
         let r = mod inner dynamic {{ \
           sig {{ use core; val g: fn(x: i64) -> i64 }}; \
           source isrcs[{ep} % i64:2]$ \
         }}; \
         let f = |x: i64| inner::g(x) + i64:1; \
         let inner_fn = inner::g"
    );
    let outer1 = format!(
        "let f = |x: i64| x + i64:{}; let inner_fn = |x: i64| x * i64:2",
        k0 + k1
    );
    let outer2 = "let f = |x: i64| nope_outer(x)";
    let osrcs = ctx.fresh();
    stmts.push(format!(
        "let {osrcs} = [{}, {}, {}]",
        super::raw_string(&outer0),
        super::raw_string(&outer1),
        super::raw_string(outer2),
    ));
    let status = ctx.fresh();
    stmts.push(super::dynamic_module(
        &status,
        &dname,
        &format!("use core; use super::{ep};"),
        "val f: fn(x: i64) -> i64; val inner_fn: fn(x: i64) -> i64",
        &format!(
            "select ({ep} % i64:4) {{ \
             i64:1 => {ep} ~ {osrcs}[i64:0]$, \
             i64:3 => {ep} ~ {osrcs}[i64:2]$, \
             i64:0 => {ep} ~ {osrcs}[i64:1]$, \
             _ => never() \
             }}"
        ),
    ));
    let saved_out = ctx.fresh();
    let saved_in = ctx.fresh();
    stmts.push(format!("let mut {saved_out}: fn(x: i64) -> i64 = never()"));
    stmts.push(format!("let mut {saved_in}: fn(x: i64) -> i64 = never()"));
    stmts.push(format!(
        "{saved_out} <- select ({ep} % i64:4) {{ i64:1 => {ep} ~ {dname}::f, _ => never() }}"
    ));
    stmts.push(format!(
        "{saved_in} <- select ({ep} % i64:4) {{ i64:1 => {ep} ~ {dname}::inner_fn, _ => never() }}"
    ));
    fold_opt_i64(ctx, stmts, &format!("{dname}::f({iname})"));
    fold_opt_i64(ctx, stmts, &format!("{saved_out}(i64:4)"));
    fold_opt_i64(ctx, stmts, &format!("{saved_in}(i64:4)"));
}

/// A ceremony step's `i64` expression, a quarter of the time over a live
/// read of a visible `i64`, which the step follows past its entry.
fn step_read(
    ctx: &GenCtx,
    rng: &mut Rng,
    st: &mut ReactiveStats,
    depth: usize,
) -> String {
    let e = exprs::gen_typed(ctx, rng, &I64, depth);
    let vars = ctx.vars_of(&I64);
    if vars.is_empty() || !chance(rng, 0.25) {
        return e;
    }
    st.live_reads += 1;
    format!("live({}) + ({e})", vars[rng.below(vars.len())])
}

/// A `seq`/`seqq` ceremony. The trigger is an injected input (one run
/// per epoch) or a burst counter restarted by an injection, whose two
/// triggers land a cycle apart so `seq` drops the second and `seqq`
/// queues it. The body is a run of [`StepKind`]s over the enriched
/// vocabulary plus the trigger and earlier step lets; every run is
/// observable through the accumulator its connects write, a run
/// counter and the last block value, all present from init, and every
/// completed run prints its value, so the oracle sees a run that an
/// abort ended whatever the program's result reads. An
/// `abort(..)` or `flush(..)` event is a cycle of a clock the ceremony's
/// input restarts (before, at, or inside the run) or an injected input
/// (which frees a run stalled since an earlier epoch). A body that can stall (an `until` on
/// a level nothing in the program is guaranteed to flip, or one that reads
/// its entry snapshot), abort, or be aborted keeps its cells out of
/// `fires_per_injection`.
fn ceremony(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    inputs: &[(String, GenType)],
    stmts: &mut Vec<String>,
    st: &mut ReactiveStats,
    fires_per_injection: &mut Vec<String>,
) {
    let (input, ity) = &inputs[rng.below(inputs.len())];
    let burst = chance(rng, 0.5);
    let (trigger, trigger_ty, burst_counter) = if burst {
        st.burst_ceremonies += 1;
        let b = ctx.fresh();
        let req = ctx.fresh();
        stmts.extend(burst_clock(&b, input, 3));
        stmts.push(format!(
            "let {req} = select {b} {{ i64:1 | i64:2 => {b}, _ => never() }}"
        ));
        ctx.push(b.clone(), I64);
        (req, I64, Some(b))
    } else {
        (input.clone(), ity.clone(), None)
    };
    let h = ctx.fresh();
    let x = ctx.fresh();
    let hbody = {
        let mark = ctx.mark();
        ctx.push(x.clone(), I64);
        let e = exprs::gen_typed(ctx, rng, &I64, 1);
        ctx.truncate(mark);
        e
    };
    let scale = 1 + rng.below(4);
    // half the time the scale is a labeled default the steps' calls
    // supply or omit (a literal: the steps' firing stays countable)
    let labels = if chance(rng, 0.5) {
        st.labeled_calls += 1;
        let k = ctx.fresh();
        stmts.push(format!(
            "let {h} = |#{k}: i64 = i64:{scale}, {x}: i64| -> i64 {x} * {k} + ({hbody})"
        ));
        vec![Label { name: k, ty: I64, optional: true }]
    } else {
        stmts.push(format!("let {h} = |{x}: i64| -> i64 {x} * i64:{scale} + ({hbody})"));
        Vec::new()
    };
    ctx.push(h.clone(), GenType::Fn { labels, params: vec![I64], ret: Box::new(I64) });
    let bad = ctx.fresh();
    stmts.push(format!(
        "let {bad} = |{x}: i64| -> [i64, Error<`Oops>] \
         select ({x} % i64:2) {{ i64:0 => error(`Oops), _ => {x} }}"
    ));
    stmts.extend(funcs::catch_counter(ctx, rng));
    let acc = ctx.fresh();
    stmts.push(format!("let mut {acc} = i64:0"));
    ctx.push(acc.clone(), I64);
    let wr = ctx.fresh();
    stmts.push(format!("let {wr} = |{x}: i64| -> i64 {{ {acc} <- {x}; {x} }}"));
    let ar = ctx.fresh();
    stmts.push(format!("let {ar} = &{acc}"));
    let bool_inputs: Vec<&str> = inputs
        .iter()
        .filter_map(|(n, t)| (*t == GenType::Bool).then_some(n.as_str()))
        .collect();
    let mut body: Vec<String> = Vec::new();
    let mut reliable = true;
    let mark = ctx.mark();
    // `seq let [mut] tv = trigger` or `seq let [mut] (tv, tk) = (trigger, k)`:
    // the steps read (and for `mut`, write) the run's own trigger
    enum Bound {
        Bare,
        One(String, bool),
        Pair(String, String, usize, bool),
    }
    let bound = match rng.below(10) {
        0..3 => Bound::One(ctx.fresh(), rng.below(2) == 0),
        3..5 => {
            st.tuple_triggers += 1;
            Bound::Pair(ctx.fresh(), ctx.fresh(), rng.below(10), rng.below(2) == 0)
        }
        _ => Bound::Bare,
    };
    match &bound {
        Bound::Bare => (),
        Bound::One(tv, true) => {
            ctx.push_mut(tv.clone(), trigger_ty.clone());
            body.push(format!("{tv} <- {}", types::literal(rng, &trigger_ty)));
        }
        Bound::One(tv, false) => ctx.push(tv.clone(), trigger_ty.clone()),
        Bound::Pair(tv, tk, _, true) => {
            ctx.push_mut(tv.clone(), trigger_ty.clone());
            ctx.push_mut(tk.clone(), I64);
            body.push(format!("{tk} <- {tk} + i64:1"));
        }
        Bound::Pair(tv, tk, _, false) => {
            ctx.push(tv.clone(), trigger_ty.clone());
            ctx.push(tk.clone(), I64);
        }
    }
    ctx.push(trigger.clone(), trigger_ty.clone());
    ctx.no_catch = true;
    let n_steps = 1 + rng.below(4);
    for i in 0..n_steps {
        let kind = STEP_KINDS[rng.below(STEP_KINDS.len())];
        st.steps[STEP_KINDS.iter().position(|k| *k == kind).unwrap()] += 1;
        match kind {
            StepKind::Let => {
                let v = ctx.fresh();
                let e = step_read(ctx, rng, st, 2);
                body.push(format!("let {v} = {e}"));
                ctx.push(v, I64);
            }
            StepKind::Call => {
                let v = ctx.fresh();
                let e = step_read(ctx, rng, st, 1);
                body.push(format!("let {v} = {h}({e})"));
                ctx.push(v, I64);
            }
            StepKind::Connect => {
                let e = step_read(ctx, rng, st, 2);
                body.push(format!("{acc} <- {e}"));
            }
            StepKind::Block => {
                let y = ctx.fresh();
                let m = ctx.mark();
                let e0 = exprs::gen_typed(ctx, rng, &I64, 1);
                ctx.push(y.clone(), I64);
                let e1 = exprs::gen_typed(ctx, rng, &I64, 1);
                ctx.truncate(m);
                body.push(format!("{{ let {y} = {e0}; {acc} <- {e1} }}"));
            }
            StepKind::Until => {
                let cond = match (&burst_counter, bool_inputs.is_empty()) {
                    (Some(b), _) if chance(rng, 0.6) => format!("{b} >= i64:3"),
                    (_, false) if chance(rng, 0.7) => {
                        reliable = false;
                        bool_inputs[rng.below(bool_inputs.len())].to_string()
                    }
                    _ => {
                        reliable = false;
                        exprs::gen_typed(ctx, rng, &GenType::Bool, 1)
                    }
                };
                let cond = if chance(rng, 0.85) {
                    st.live_reads += 1;
                    format!("live({cond})")
                } else {
                    reliable = false;
                    format!("({cond})")
                };
                body.push(format!("until {cond}"));
            }
            StepKind::Try => {
                let t = ctx.fresh();
                let e = exprs::gen_typed(ctx, rng, &I64, 1);
                let with = if chance(rng, 0.8) {
                    exprs::gen_typed(ctx, rng, &I64, 1)
                } else {
                    reliable = false;
                    "e?".to_string()
                };
                body.push(format!(
                    "let {t} = try {{ {bad}({e})? }} with(e) {{ {with} }}"
                ));
                ctx.push(t, I64);
            }
            StepKind::Abort => {
                reliable = false;
                let w = ctx.fresh();
                let e = exprs::gen_typed(ctx, rng, &I64, 1);
                body.push(format!("let {w} = {bad}({e})?"));
                ctx.push(w, I64);
            }
            StepKind::Print => {
                let vars = ctx.vars_of(&I64);
                let v = vars[rng.below(vars.len())];
                body.push(format!("println(\"s{i} [{v}]\")"));
            }
            StepKind::Write => {
                let w = ctx.fresh();
                let r = ctx.fresh();
                let e = exprs::gen_typed(ctx, rng, &I64, 1);
                body.push(format!("let {w} = {wr}({e})"));
                body.push(format!("let {r} = {acc} * i64:2"));
                ctx.push(w, I64);
                ctx.push(r, I64);
            }
            StepKind::Deref => {
                let d = ctx.fresh();
                let e = exprs::gen_typed(ctx, rng, &I64, 1);
                body.push(format!("let {d} = *{ar} + {e}"));
                ctx.push(d, I64);
            }
            StepKind::Await => {
                let w = ctx.fresh();
                match &burst_counter {
                    Some(b) if chance(rng, 0.5) => {
                        body.push(format!("let {w} = await({b})"));
                        ctx.push(w, I64);
                    }
                    _ => {
                        // the next injection of the input: a later epoch's
                        reliable = false;
                        let (input, ty) = &inputs[rng.below(inputs.len())];
                        body.push(format!("let {w} = await({input})"));
                        ctx.push(w, ty.clone());
                    }
                }
            }
            StepKind::Nested => {
                let v = ctx.fresh();
                let q = ctx.fresh();
                let m = ctx.mark();
                let e0 = exprs::gen_typed(ctx, rng, &I64, 1);
                ctx.push(q.clone(), I64);
                let e1 = exprs::gen_typed(ctx, rng, &I64, 1);
                ctx.truncate(m);
                body.push(format!(
                    "let {v} = seq {{ let {q} = {e0}; {acc} <- {q}; {q} + ({e1}) }}"
                ));
                ctx.push(v, I64);
            }
        }
    }
    let tail = exprs::gen_typed(ctx, rng, &I64, 2);
    body.push(tail);
    ctx.no_catch = false;
    ctx.truncate(mark);
    let queued = chance(rng, 0.5);
    if queued {
        st.seqqs += 1;
    } else {
        st.seqs += 1;
    }
    // A run starts the cycle after its trigger and an event counts from
    // the cycle after that, so a clock restarted by the ceremony's input
    // puts the event before, at, or inside the run by its cycle number. A
    // body is only a few cycles long, so most clocked events also get a
    // wait on the same clock that holds the run open past them.
    let mut clock: Option<String> = None;
    let mut run_event = |ctx: &mut GenCtx,
                         stmts: &mut Vec<String>,
                         body: &mut Vec<String>,
                         rng: &mut Rng| {
        if chance(rng, 0.2) {
            return inputs[rng.below(inputs.len())].0.clone();
        }
        let k = clock.get_or_insert_with(|| {
            let k = ctx.fresh();
            stmts.extend(burst_clock(&k, input, 6));
            k
        });
        let at = 1 + rng.below(5);
        if chance(rng, 0.7) {
            let wait = format!("until live({k} >= i64:{})", at + 1 + rng.below(6 - at));
            body.insert(rng.below(body.len()), wait);
        }
        format!("select {k} {{ i64:{at} => {k}, _ => never() }}")
    };
    let mut head = trigger.clone();
    if chance(rng, 0.4) {
        st.aborts += 1;
        reliable = false;
        head.push_str(&format!("; abort({})", run_event(ctx, stmts, &mut body, rng)));
    }
    if queued && chance(rng, 0.3) {
        st.flushes += 1;
        reliable = false;
        head.push_str(&format!("; flush({})", run_event(ctx, stmts, &mut body, rng)));
    }
    let done = ctx.fresh();
    let kw = if queued { "seqq" } else { "seq" };
    let clauses = &head[trigger.len()..];
    let seq_over = |trig: &str| {
        let head = match &bound {
            Bound::Bare => trig.to_string(),
            Bound::One(tv, false) => format!("let {tv} = {trig}"),
            Bound::One(tv, true) => format!("let mut {tv} = {trig}"),
            Bound::Pair(tv, tk, k, false) => {
                format!("let ({tv}, {tk}) = ({trig}, i64:{k})")
            }
            Bound::Pair(tv, tk, k, true) => {
                format!("let mut ({tv}, {tk}) = ({trig}, i64:{k})")
            }
        };
        format!("{kw} {head}{clauses} {{ {} }}", body.join("; "))
    };
    match rng.below(6) {
        // a machine per instance: the ceremony in a lambda
        0 => {
            let cf = ctx.fresh();
            let tp = ctx.fresh();
            let ty = trigger_ty.render();
            stmts.push(format!("let {cf} = |{tp}: {ty}| {}", seq_over(&tp)));
            stmts.push(format!("let {done} = {cf}({trigger})"));
        }
        // a machine in a select arm, reset when the arm sleeps
        1 if trigger_ty == I64 => {
            reliable = false;
            stmts.push(format!(
                "let {done} = select ({trigger} % i64:2) {{ i64:0 => {}, _ => never() }}",
                seq_over(&trigger)
            ));
        }
        _ => stmts.push(format!("let {done} = {}", seq_over(&trigger))),
    }
    let runs = ctx.fresh();
    let last = ctx.fresh();
    stmts.push(format!("println(\"run [{done}]\")"));
    stmts.push(format!("let mut {runs} = i64:0"));
    stmts.push(format!("{runs} <- {done} ~ ({runs} + i64:1)"));
    stmts.push(format!("let mut {last} = i64:0"));
    stmts.push(format!("{last} <- {done}"));
    if reliable {
        st.reliable_ceremonies += 1;
        fires_per_injection.push(runs.clone());
    }
    ctx.push(runs, I64);
    ctx.push(last, I64);
}

/// The deliberate runaway: an input-free single burst (no schedule)
/// that never quiesces; the trace's cycle budget cuts it deterministically.
fn gen_runaway_burst(rng: &mut Rng) -> (String, ReactiveStats) {
    let mut ctx = GenCtx::new();
    let mut stats = ReactiveStats::default();
    let mut stmts: Vec<String> = Vec::new();
    let r = ctx.fresh();
    stmts.push(format!("let mut {r} = i64:0"));
    stmts.push(format!("{r} <- {r} + i64:1"));
    ctx.push(r.clone(), I64);
    stats.runaway = true;
    if chance(rng, 0.5) {
        counter(&mut ctx, rng, &mut stmts, &mut stats);
    }
    let val = exprs::gen_typed(&ctx, rng, &I64, 2);
    let body = format!("{{ {}; ({r} + ({val})) }}", stmts.join("; "));
    (Schedule::default().render(&body), stats)
}

#[cfg(test)]
#[path = "reactive_test.rs"]
mod test;
