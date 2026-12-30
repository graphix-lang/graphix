//! The on twin: an `on` block beside the form its rule says it stands for
//! (`design/on_blocks.md`), written out by hand over a second copy of the
//! state, with an in-program verdict ([`crate::TWIN_TAG`]).
//!
//! `on` is lowered by a rewrite of the syntax tree that both engines share,
//! so they run the same lowered program and no comparison of them sees a
//! bug in the rewrite. This generator states the rule a second time, over
//! a small tree of its own that says which reads are the block's own and
//! which are taken at the event, and the program compares the two: each
//! state variable's writes and each block's value, cycle by cycle.
//!
//! The independent hand-written oracle models event-clocked reads, waking-arm
//! value selects (tracking arm transitions via `uniq` of the arm index so
//! waking arms read `*r`, borrows, `&(*rs).v`, `&rows2[c % 2]`, 0-arg lambdas,
//! and labeled defaults on events and genuine arm wakes), waking-arm `&rows2[i]`
//! statement places, nested `on` blocks calling outer deref and live-ref
//! lambdas (passing the calling block's pulse into hand-written lambdas),
//! escaped lambdas called outside their defining block (including in the
//! defining block's event cycle), external HOFs, nested `on` triggers inside
//! lambdas, `fresh` and `seq` blocks inside `on`, and 0-arg live-capture calls
//! in statement and arm-value positions. One program in four is a naming twin
//! instead: the block beside itself with every `*r` made through a `let` of `r`,
//! in any arm.
//!
//! Not drawn: a glob `use` in the block (not modeled by the twin's
//! syntax tree), `catch` and dynamic modules (refused).

use super::chance;
use crate::{mutate::Rng, schedule::Schedule};
use std::{
    collections::{BTreeMap, BTreeSet},
    fmt::Write,
};

const STATES: usize = 3;

/// A way the hand-written form is made wrong, to measure what the twin
/// sees.
#[derive(Clone, Copy, PartialEq, Debug)]
#[cfg_attr(not(test), allow(dead_code))]
pub(crate) enum Fault {
    None,
    /// A read of a value bound outside the block follows it, as a read
    /// the lowering missed would.
    LiveOuter,
    /// Nothing is fired by the event.
    NoRoot,
    /// A constant a call takes beside an argument that fires is left as
    /// written, so a callee driven by that parameter runs once.
    BareArg,
    /// A constant is fired where it is written, so it has no value in an
    /// arm that was not running at the last event.
    InPlace,
    /// Non-hoistable expressions (0-arg call, `?`, `1/0`, `&mut <const>`) in an
    /// untaken select arm are hoisted ahead of the block.
    HoistUntaken,
    /// The other side of a naming twin reads its reference live.
    LiveNamed,
    /// Waking-arm derefs in the hand-written oracle omit arm wakes.
    StaleWake,
    /// Calls to outer lambdas inside nested `on` blocks use the outer pulse.
    OuterClock,
}

#[derive(Clone, Copy)]
enum UntakenKind {
    ZeroCall,
    QopCast,
    DivZero,
    MutConst,
}

#[derive(Clone)]
enum WakeArm {
    Deref,
    Borrow,
    CallBorrow,
    MapBorrow,
    ByRefDeref,
    IndexPlace,
    ZeroLam(String),
    DefaultCall(String, i64),
}

#[derive(Clone)]
enum E {
    Lit(i64),
    /// A binding made outside the block: read as it stood at the event.
    Outer(String),
    /// State variable `i`, which the block may write: likewise.
    State(usize),
    /// A name the block makes, or a parameter.
    Own(String),
    /// `live(v)`: `v` where it stands.
    Live(String),
    /// `*r`, where `r` is a reference to `x` made outside the block.
    Deref,
    /// Read through `&(*rs).v`, where `rs = &rows[c % 2]` moves every cycle.
    ByRefDeref,
    /// Read `(*rq).v` through an outer-block alias `let rq = rs;` of moving `rs`.
    MovingAlias,
    Bin(Box<E>, &'static str, Box<E>),
    /// A call by name: of `h`, defined outside, or a lambda the block made.
    Call(String, Box<E>),
    /// A call of a 0-arg lambda made in an `on` block.
    Call0(String),
    /// A call of a labeled-default lambda (`|#d = *r, q: i64| ...`), omitting `#d`.
    CallDef(String, Box<E>),
    /// A call of an `on`-block lambda through an external HOF.
    Hof(String, Box<E>),
    /// A call of `h2`, defined outside, which counts the fires of its
    /// second argument: every argument a call takes is the event's.
    Call2(Box<E>, Box<E>),
    Sel(Box<E>, Vec<(Pat, Option<E>, E)>),
    /// `{ let n = v; e }`
    Blk(String, Box<E>, Box<E>),
}

#[derive(Clone)]
enum Pat {
    Lit(i64),
    Bind(String),
    Wild,
}

enum S {
    Write(usize, E),
    Let(String, E),
    /// `let g = |q: i64| e`
    Lam(String, String, E),
    /// `let z = || e`
    Lam0(String, E),
    /// `let gd = |#d = *r, q: i64| d + e`
    LamDef(String, String, E),
    /// `let w = |q: i64| s <- e`
    Writer(String, String, usize, E),
    /// `w(e)`, for its write.
    Do(String, E),
    Sel(E, Vec<(Pat, Option<E>, Vec<S>)>),
    /// Value select over `live(y) % 3` testing waking-arm derefs, borrows,
    /// 0-arg lambdas, `&(*rs).v`, and labeled defaults in the independent oracle.
    WakeVal(usize, [WakeArm; 3]),
    /// Nested `on` with a call-clocked trigger inside a lambda.
    NestedTrig(usize),
    /// `fresh j` inside `on` calling an `on`-block lambda.
    FreshInOn(usize),
    /// `fresh` inside `on` whose event calls an `on`-block lambda (`true`: live arg).
    FreshEvent(usize, bool),
    /// A 0-arg call to an outer live-capture function in a sampled-scrutinee arm.
    ArmZeroCall(usize),
    /// A 0-arg call to an outer live-capture function written directly as an arm's value.
    ArmZeroCallVal(usize),
    /// A live reference in an outer block's lambda called in a nested `on`.
    OuterLiveRef(usize),
    /// `&rows2[c % 2]` borrowed in a waking arm that writes through `*row`.
    WakeIndexPlace(usize),
    /// A `seq` inside an `on` calling a lambda of the enclosing `on` block.
    SeqInOn(usize, bool),
    /// A reference arriving 2 cycles after the event (`true`: in a lambda, `false`: arm).
    LateRef(usize, bool),
    /// A live reference re-firing at the same target (`true`: in a lambda, `false`: arm).
    LiveRefire(usize, bool),
    /// `on .. { .. }` in a block, bound to a name or not.
    On(Option<String>, Box<Block>),
    /// An untaken `select flg { true => <non-hoistable>, false => state <- e }`.
    Untaken(UntakenKind, usize, E),
}

enum Clock {
    /// `on k`: the block samples the event's name as it fires.
    Name(String),
    /// `on e`
    Expr(String),
    /// `on let pat = e`
    Let(String, String),
}

struct Block {
    clock: Clock,
    /// Emit `let rq = rs;` at the start of the top-level `on` block.
    alias_rs: bool,
    body: Vec<S>,
    tail: E,
}

/// What a point in a block's text can name.
#[derive(Clone)]
struct Scope {
    own: Vec<String>,
    outer: Vec<String>,
    lams: Vec<String>,
    lams0: Vec<String>,
    lamdefs: Vec<String>,
    writers: Vec<String>,
    /// The values and functions here that can fire between two events.
    moving: Vec<String>,
    /// The functions here that read through `r` where they are called.
    through: Vec<String>,
    /// Whether this is in an arm that can wake between two events.
    wakes: bool,
    /// Whether the top-level `x`, `y`, `j`, and `c` bindings remain unshadowed.
    x_live: bool,
    y_live: bool,
    j_live: bool,
    c_live: bool,
    /// Whether this scope is the top-level `on` block (where `let rq = rs;` lives).
    has_rq: bool,
}

impl Scope {
    fn moves(&self, e: &E) -> bool {
        match e {
            E::Lit(_)
            | E::Outer(_)
            | E::State(_)
            | E::Deref
            | E::ByRefDeref
            | E::MovingAlias => false,
            E::Live(_) => true,
            E::Own(n) => self.moving.contains(n),
            E::Bin(a, _, b) | E::Call2(a, b) => self.moves(a) || self.moves(b),
            E::Call(f, a) => f == "h" || self.moving.contains(f) || self.moves(a),
            E::Call0(z) => self.moving.contains(z),
            E::CallDef(gd, a) | E::Hof(gd, a) => {
                self.moving.contains(gd) || self.moves(a)
            }
            E::Sel(s, arms) => {
                self.moves(s)
                    || arms.iter().any(|(_, g, x)| {
                        g.as_ref().is_some_and(|g| self.moves(g)) || self.moves(x)
                    })
            }
            E::Blk(_, v, x) => self.moves(v) || self.moves(x),
        }
    }

    /// `n` made here as `value` is.
    fn with_value(&self, n: &str, value: &E) -> Scope {
        let mut sc = self.with_own(n);
        if self.moves(value) {
            sc.moving.push(n.to_string())
        }
        sc
    }

    /// The function `f` made here, of `body`.
    fn made(&mut self, f: &str, body: &E) {
        if self.moves(body) {
            self.moving.push(f.to_string())
        }
        if derefs(body, &self.through) {
            self.through.push(f.to_string())
        }
    }

    /// Without the functions that read through `r`, where a statement select
    /// arm waking between two events must not fire writes.
    fn reads_nothing_through(&mut self) {
        let through = &self.through;
        self.lams.retain(|l| !through.contains(l));
        self.lams0.retain(|l| !through.contains(l));
        self.lamdefs.retain(|l| !through.contains(l));
        self.writers.retain(|w| !through.contains(w));
    }

    fn with_own(&self, n: &str) -> Scope {
        let mut sc = self.clone();
        sc.outer.retain(|o| o != n);
        if n == "x" {
            sc.x_live = false;
        }
        if n == "y" {
            sc.y_live = false;
        }
        if n == "j" {
            sc.j_live = false;
        }
        if n == "c" {
            sc.c_live = false;
        }
        if !sc.own.iter().any(|o| o == n) {
            sc.own.push(n.to_string())
        }
        sc
    }
}

/// Whether `e` reads through `r` or `rs`, directly or via a known deref lambda.
fn derefs(e: &E, through: &[String]) -> bool {
    match e {
        E::Deref | E::ByRefDeref | E::MovingAlias | E::CallDef(..) => true,
        E::Lit(_) | E::Outer(_) | E::State(_) | E::Own(_) | E::Live(_) => false,
        E::Bin(a, _, b) | E::Call2(a, b) => derefs(a, through) || derefs(b, through),
        E::Call(f, a) | E::Hof(f, a) => {
            through.iter().any(|t| t == f) || derefs(a, through)
        }
        E::Call0(z) => through.iter().any(|t| t == z),
        E::Sel(s, arms) => {
            derefs(s, through)
                || arms.iter().any(|(_, g, x)| {
                    g.as_ref().is_some_and(|g| derefs(g, through)) || derefs(x, through)
                })
        }
        E::Blk(_, v, x) => derefs(v, through) || derefs(x, through),
    }
}

struct Gen<'a> {
    rng: &'a mut Rng,
    next: usize,
    /// Whether this is a naming twin, which reads through `r` anywhere.
    naming: bool,
}

impl Gen<'_> {
    fn fresh(&mut self, prefix: &str) -> String {
        self.next += 1;
        format!("{prefix}{}", self.next)
    }

    fn pick(&mut self, of: &[String]) -> String {
        of[self.rng.below(of.len())].clone()
    }

    fn lit(&mut self) -> E {
        E::Lit(self.rng.below(6) as i64)
    }

    fn leaf(&mut self, sc: &Scope) -> E {
        match self.rng.below(12) {
            0 | 1 => self.lit(),
            2..=4 => E::State(self.rng.below(STATES)),
            5..=7 if !sc.outer.is_empty() => E::Outer(self.pick(&sc.outer)),
            8 | 9 if !sc.own.is_empty() => E::Own(self.pick(&sc.own)),
            8 | 9 if !sc.outer.is_empty() => E::Outer(self.pick(&sc.outer)),
            10 => {
                let v = ["x", "y"][self.rng.below(2)];
                match sc.outer.iter().any(|o| o == v) {
                    true => E::Live(v.to_string()),
                    false => self.lit(),
                }
            }
            // CR gemini for claude: [test-gap/medium] In the 75% `naming ==
            // false` (`On` vs independent `Hand`) twin, `E::Deref` and
            // deref-bearing lambdas are banned from waking arms (`!sc.wakes`,
            // `sc.reads_nothing_through()`) and all nested `on` blocks, while
            // the 25% `naming == true` twin compares `on { *r }` against `on {
            // let rr = r; *rr }` — running the exact same `ON_ARM_DEREF` /
            // `ON_DEREF` compiler path on both sides so shared bugs cancel out.
            // `on_twin` also never draws `select` inside lambdas, 0-arg
            // lambdas, `&v`/`&place` borrows in arms, or labeled defaults,
            // hiding (rev1228g-18)-(rev1228g-22) and (rev1228g-43)-(rev1228g-44)
            // from the soak. Model waking-arm derefs, nested `on` blocks, and
            // call-clocked lambdas in the independent `Hand` oracle.
            // (rev1228g-45)
            // 2026-12-28 gemini: Pinned by on_twin_shapes_are_drawn,
            // on_twin_independent_oracle_covers_wakes_and_nested_clocks, and
            // on_twin_soak_300_seeds.
            // 2026-12-29 claude: The generator draws more shapes now, but its
            // hand-written twin still cannot see the bugs this batch brought in:
            // (rev1229-07), (rev1229-08), (rev1229-09) and (rev1229-10) all got
            // past it. Of the three tests named above, on_twin_soak_300_seeds is
            // ignored, so nothing runs it. What is left: draw a zero-argument
            // call in an arm, a reference that arrives late or fires again, a
            // labeled default that reads through a reference, and a fresh block
            // whose event is made in the block; and run a short seeded batch in
            // the gate.
            11 if self.naming || !sc.wakes => {
                if chance(self.rng, 0.25) {
                    E::ByRefDeref
                } else {
                    E::Deref
                }
            }
            _ => self.lit(),
        }
    }

    fn bin(&mut self, a: E, b: E) -> E {
        E::Bin(Box::new(a), ["+", "-", "*"][self.rng.below(3)], Box::new(b))
    }

    fn expr(&mut self, sc: &Scope, depth: usize) -> E {
        if depth == 0 || chance(self.rng, 0.3) {
            return self.leaf(sc);
        }
        match self.rng.below(12) {
            0..=4 => {
                let (a, b) = (self.expr(sc, depth - 1), self.expr(sc, depth - 1));
                self.bin(a, b)
            }
            5 => {
                let f = match sc.lams.is_empty() || chance(self.rng, 0.3) {
                    true => "h".to_string(),
                    false => self.pick(&sc.lams),
                };
                if f != "h" && chance(self.rng, 0.55) {
                    E::Hof(f, Box::new(self.value(sc, depth - 1)))
                } else {
                    E::Call(f, Box::new(self.value(sc, depth - 1)))
                }
            }
            6 => {
                let a = self.value(sc, depth - 1);
                let b = match chance(self.rng, 0.7) {
                    true => self.lit(),
                    false => self.value(sc, depth - 1),
                };
                E::Call2(Box::new(a), Box::new(b))
            }
            7 | 8 => {
                let scrutinee = self.scrutinee(sc, depth - 1);
                let arms = self.arms(sc, &scrutinee, |g, sc, _| g.expr(sc, depth - 1));
                E::Sel(Box::new(scrutinee), arms)
            }
            9 if !sc.lams0.is_empty() => E::Call0(self.pick(&sc.lams0)),
            10 if !sc.lamdefs.is_empty() => {
                E::CallDef(self.pick(&sc.lamdefs), Box::new(self.value(sc, depth - 1)))
            }
            _ => {
                let n = self.fresh("t");
                let v = self.expr(sc, depth - 1);
                let x = self.expr(&sc.with_value(&n, &v), depth - 1);
                E::Blk(n, Box::new(v), Box::new(x))
            }
        }
    }

    fn scrutinee(&mut self, sc: &Scope, depth: usize) -> E {
        E::Bin(Box::new(self.expr(sc, depth)), "%", Box::new(E::Lit(3)))
    }

    /// A binder: a new name, or one that shadows a value outside the block.
    fn binder(&mut self, sc: &Scope, prefix: &str) -> String {
        match !sc.outer.is_empty() && chance(self.rng, 0.35) {
            true => self.pick(&sc.outer),
            false => self.fresh(prefix),
        }
    }

    /// The arms of a select of `scrutinee`: literals, a guarded binder now
    /// and then, and a last arm that takes the rest. `body` is told
    /// whether its arm is the last.
    fn arms<T>(
        &mut self,
        sc: &Scope,
        scrutinee: &E,
        mut body: impl FnMut(&mut Self, &Scope, bool) -> T,
    ) -> Vec<(Pat, Option<E>, T)> {
        let mut sc = sc.clone();
        sc.wakes |= sc.moves(scrutinee);
        let guarded = chance(self.rng, 0.4).then(|| {
            let n = self.binder(&sc, "n");
            let inner = sc.with_value(&n, scrutinee);
            let than = self.leaf(&inner);
            sc.wakes |= inner.moves(&than);
            (n.clone(), E::Bin(Box::new(E::Own(n)), ">", Box::new(than)))
        });
        if sc.wakes && !self.naming {
            sc.reads_nothing_through()
        }
        let mut arms = Vec::new();
        let first = self.rng.below(3);
        for i in 0..self.rng.below(3) {
            arms.push((Pat::Lit(((first + i) % 3) as i64), None, body(self, &sc, false)))
        }
        if let Some((n, guard)) = guarded {
            let inner = sc.with_value(&n, scrutinee);
            arms.push((Pat::Bind(n), Some(guard), body(self, &inner, false)))
        }
        if chance(self.rng, 0.5) {
            arms.push((Pat::Wild, None, body(self, &sc, true)))
        } else {
            let n = self.binder(&sc, "n");
            let inner = sc.with_value(&n, scrutinee);
            arms.push((Pat::Bind(n), None, body(self, &inner, true)))
        }
        arms
    }

    /// A value, a constant now and then: what the event alone fires.
    fn value(&mut self, sc: &Scope, depth: usize) -> E {
        match chance(self.rng, 0.2) {
            true => self.lit(),
            false => self.expr(sc, depth),
        }
    }

    fn write(&mut self, sc: &Scope) -> S {
        match !sc.writers.is_empty() && chance(self.rng, 0.25) {
            true => S::Do(self.pick(&sc.writers), self.value(sc, 1)),
            false => S::Write(self.rng.below(STATES), self.value(sc, 2)),
        }
    }

    /// A select a live read of `y` wakes between two events (`y` moves
    /// every fourth cycle, through every arm), whose arms write what a live
    /// read of `v` drives over a constant: the constant stands there as a
    /// read does, though no event found the arm running.
    fn woken(&mut self, sc: &Scope, v: &str) -> S {
        let live = |sc: &Scope, v: &str| {
            sc.outer.iter().any(|o| o == v).then(|| Box::new(E::Live(v.to_string())))
        };
        let Some(wakes) = live(sc, "y") else { return self.write(sc) };
        let scrutinee = E::Bin(wakes, "%", Box::new(E::Lit(3)));
        let arms = self.arms(sc, &scrutinee, |g, sc, _| {
            let Some(read) = live(sc, v) else { return vec![g.write(sc)] };
            let value = match g.rng.below(3) {
                0 => E::Call2(Box::new(g.lit()), read),
                1 => E::Call("h".to_string(), Box::new(g.lit())),
                _ => {
                    let t = g.fresh("t");
                    let call = E::Call2(Box::new(E::Own(t.clone())), read);
                    E::Blk(t, Box::new(g.lit()), Box::new(call))
                }
            };
            vec![S::Write(g.rng.below(STATES), value)]
        });
        S::Sel(scrutinee, arms)
    }

    /// A lambda's body: reads, arithmetic, calls (including named `on` helpers
    /// and HOFs), and selects over `q`, which the event fires nothing in.
    fn lambda_body(&mut self, sc: &Scope, q: Option<&str>, depth: usize) -> E {
        if depth == 0 || chance(self.rng, 0.3) {
            return match self.rng.below(9) {
                0 | 1 if q.is_some() => E::Own(q.unwrap().to_string()),
                2 => self.lit(),
                3 | 4 => E::State(self.rng.below(STATES)),
                5 | 6 if !sc.outer.is_empty() => E::Outer(self.pick(&sc.outer)),
                7 => {
                    if sc.has_rq && chance(self.rng, 0.5) {
                        E::MovingAlias
                    } else {
                        E::ByRefDeref
                    }
                }
                _ => E::Deref,
            };
        }
        match self.rng.below(6) {
            0 => {
                let a = self.lambda_body(sc, q, depth - 1);
                E::Call("h".to_string(), Box::new(a))
            }
            1 if !sc.lams.is_empty() => {
                let f = self.pick(&sc.lams);
                let arg = if chance(self.rng, 0.5) {
                    self.lit()
                } else {
                    self.lambda_body(sc, q, depth - 1)
                };
                if chance(self.rng, 0.4) {
                    E::Hof(f, Box::new(arg))
                } else {
                    E::Call(f, Box::new(arg))
                }
            }
            2 if !sc.lamdefs.is_empty() => {
                let gd = self.pick(&sc.lamdefs);
                let arg = q.map(|q| E::Own(q.to_string())).unwrap_or_else(|| self.lit());
                E::CallDef(gd, Box::new(arg))
            }
            3 if q.is_some() => {
                let qn = q.unwrap().to_string();
                let scr = E::Bin(Box::new(E::Own(qn)), "%", Box::new(E::Lit(3)));
                let a0 = self.lambda_body(sc, q, depth - 1);
                let a1 = self.lambda_body(sc, q, depth - 1);
                let a2 = self.lambda_body(sc, q, depth - 1);
                E::Sel(
                    Box::new(scr),
                    vec![
                        (Pat::Lit(0), None, a0),
                        (Pat::Lit(1), None, a1),
                        (Pat::Wild, None, a2),
                    ],
                )
            }
            _ => {
                let a = self.lambda_body(sc, q, depth - 1);
                let b = self.lambda_body(sc, q, depth - 1);
                self.bin(a, b)
            }
        }
    }

    fn wake_arm(&mut self, sc: &Scope) -> WakeArm {
        let can_borrow = sc.x_live;
        match self.rng.below(8) {
            0 => WakeArm::Deref,
            1 if can_borrow => WakeArm::Borrow,
            2 if can_borrow => WakeArm::CallBorrow,
            3 if can_borrow => WakeArm::MapBorrow,
            4 => WakeArm::ByRefDeref,
            5 if sc.c_live => WakeArm::IndexPlace,
            6 if !sc.lams0.is_empty() => WakeArm::ZeroLam(self.pick(&sc.lams0)),
            7 if !sc.lamdefs.is_empty() => {
                WakeArm::DefaultCall(self.pick(&sc.lamdefs), self.rng.below(6) as i64)
            }
            _ if can_borrow => WakeArm::Borrow,
            _ => WakeArm::Deref,
        }
    }

    fn wake_val(&mut self, sc: &Scope) -> Option<S> {
        sc.y_live.then(|| {
            let arms = [self.wake_arm(sc), self.wake_arm(sc), self.wake_arm(sc)];
            S::WakeVal(self.rng.below(STATES), arms)
        })
    }

    fn nested_trig(&mut self, sc: &Scope) -> Option<S> {
        sc.y_live.then(|| S::NestedTrig(self.rng.below(STATES)))
    }

    fn fresh_in_on(&mut self, sc: &Scope) -> Option<S> {
        (sc.x_live && sc.j_live).then(|| S::FreshInOn(self.rng.below(STATES)))
    }

    fn untaken(&mut self, sc: &Scope) -> S {
        let kind = match self.rng.below(4) {
            0 => UntakenKind::ZeroCall,
            1 => UntakenKind::QopCast,
            2 => UntakenKind::DivZero,
            _ => UntakenKind::MutConst,
        };
        S::Untaken(kind, self.rng.below(STATES), self.value(sc, 1))
    }

    fn stmt(&mut self, sc: &mut Scope, depth: usize, out: &mut Vec<S>) {
        match self.rng.below(16) {
            3 | 4 => {
                let v = ["x", "y"][self.rng.below(2)];
                out.push(self.woken(sc, v))
            }
            5 | 6 => {
                let n = self.binder(sc, "m");
                let v = self.value(sc, 2);
                *sc = sc.with_value(&n, &v);
                out.push(S::Let(n, v));
            }
            7 => {
                let (g, q) = (self.fresh("g"), self.fresh("q"));
                let read = self.lambda_body(sc, Some(&q), 1);
                let body = self.bin(E::Own(q.clone()), read);
                sc.made(&g, &body);
                out.push(S::Lam(g.clone(), q, body));
                sc.lams.push(g.clone());
                if chance(self.rng, 0.5) {
                    let arg = if sc.y_live && chance(self.rng, 0.5) {
                        E::Live("y".to_string())
                    } else {
                        self.value(sc, 1)
                    };
                    let call = if chance(self.rng, 0.5) {
                        E::Hof(g, Box::new(arg))
                    } else {
                        E::Call(g, Box::new(arg))
                    };
                    out.push(S::Write(self.rng.below(STATES), call));
                }
            }
            8 => {
                let (w, q) = (self.fresh("w"), self.fresh("q"));
                let read = self.lambda_body(sc, Some(&q), 1);
                let body = E::Bin(Box::new(E::Own(q.clone())), "+", Box::new(read));
                sc.made(&w, &body);
                out.push(S::Writer(w.clone(), q, self.rng.below(STATES), body));
                out.push(S::Do(w.clone(), self.value(sc, 1)));
                sc.writers.push(w)
            }
            9..=11 => {
                let scrutinee = self.scrutinee(sc, 1);
                let arms = self.arms(sc, &scrutinee, |g, sc, last| {
                    let n = match last && chance(g.rng, 0.4) {
                        true => 0,
                        false => 1 + g.rng.below(2),
                    };
                    (0..n).map(|_| g.write(sc)).collect::<Vec<S>>()
                });
                out.push(S::Sel(scrutinee, arms))
            }
            12 | 13 if depth > 0 => {
                let inner = self.block(Some(sc), depth - 1);
                let bind = chance(self.rng, 0.4).then(|| self.fresh("v"));
                if let Some(n) = &bind {
                    sc.own.push(n.clone());
                    sc.moving.push(n.clone())
                }
                out.push(S::On(bind, Box::new(inner)))
            }
            14 => {
                let z = self.fresh("z");
                let lit = self.lit();
                let body = self.bin(E::Deref, lit);
                sc.made(&z, &body);
                out.push(S::Lam0(z.clone(), body));
                sc.lams0.push(z);
            }
            15 => {
                let (gd, q) = (self.fresh("d"), self.fresh("q"));
                let lit = self.lit();
                let rhs = self.bin(E::Own(q.clone()), lit);
                sc.through.push(gd.clone());
                out.push(S::LamDef(gd.clone(), q, rhs));
                sc.lamdefs.push(gd.clone());
                if sc.y_live && chance(self.rng, 0.6) {
                    out.push(S::Write(
                        self.rng.below(STATES),
                        E::CallDef(gd, Box::new(E::Live("y".to_string()))),
                    ));
                }
            }
            _ => out.push(self.write(sc)),
        }
    }

    /// A block clocked by `k` at the top, and inside another by `j` or by
    /// a name the outer block can read as its own.
    fn block(&mut self, parent: Option<&Scope>, depth: usize) -> Block {
        let ev = match parent {
            Some(p) if !p.own.is_empty() && chance(self.rng, 0.3) => self.pick(&p.own),
            Some(_) => "j".to_string(),
            None => "k".to_string(),
        };
        let (clock, own) = match self.rng.below(10) {
            0..=5 => (Clock::Name(ev.clone()), vec![]),
            6 | 7 => (Clock::Expr(format!("({ev} + 1)")), vec![]),
            8 => {
                let p = self.fresh("p");
                (Clock::Let(p.clone(), ev.clone()), vec![p])
            }
            _ => {
                let (p, q) = (self.fresh("p"), self.fresh("p"));
                (Clock::Let(format!("({p}, {q})"), format!("({ev}, c)")), vec![p, q])
            }
        };
        let mut outer: Vec<String> = match parent {
            Some(p) => p.outer.iter().chain(p.own.iter()).cloned().collect(),
            None => ["x", "y", "late", "c"].iter().map(|s| s.to_string()).collect(),
        };
        if !outer.contains(&ev) {
            outer.push(ev)
        }
        outer.retain(|o| !own.contains(o));
        let mut sc = Scope {
            own,
            outer,
            lams: parent.map(|p| p.lams.clone()).unwrap_or_default(),
            lams0: parent.map(|p| p.lams0.clone()).unwrap_or_default(),
            lamdefs: parent.map(|p| p.lamdefs.clone()).unwrap_or_default(),
            writers: parent.map(|p| p.writers.clone()).unwrap_or_default(),
            moving: parent.map(|p| p.moving.clone()).unwrap_or_default(),
            through: parent.map(|p| p.through.clone()).unwrap_or_default(),
            wakes: false,
            x_live: parent.map_or(true, |p| p.x_live),
            y_live: parent.map_or(true, |p| p.y_live),
            j_live: parent.map_or(true, |p| p.j_live),
            c_live: parent.map_or(true, |p| p.c_live),
            has_rq: parent.is_none(),
        };
        // the names of the block around it are its samples, while its
        // functions still fire on the outer block's clock
        sc.moving.clear();
        sc.moving.extend(
            sc.lams
                .iter()
                .chain(&sc.lams0)
                .chain(&sc.lamdefs)
                .chain(&sc.writers)
                .cloned(),
        );
        let mut body = Vec::new();
        if parent.is_none() && chance(self.rng, 0.4) {
            let (g, q) = (self.fresh("g"), self.fresh("q"));
            let read = self.lambda_body(&sc, Some(&q), 1);
            let deref = if chance(self.rng, 0.5) { E::MovingAlias } else { E::Deref };
            let lam_body =
                self.bin(E::Own(q.clone()), E::Bin(Box::new(deref), "+", Box::new(read)));
            sc.made(&g, &lam_body);
            body.push(S::Lam(g.clone(), q, lam_body));
            sc.lams.push(g);
        }
        for _ in 0..2 + self.rng.below(4) {
            self.stmt(&mut sc, depth, &mut body)
        }
        if parent.is_none() && chance(self.rng, 0.6) {
            body.push(self.untaken(&sc));
        }
        if parent.is_some() && !sc.through.is_empty() && chance(self.rng, 0.75) {
            let outer_lams: Vec<String> =
                sc.lams.iter().filter(|l| sc.through.contains(l)).cloned().collect();
            if !outer_lams.is_empty() {
                let f = self.pick(&outer_lams);
                let arg = self.lit();
                body.push(S::Write(self.rng.below(STATES), E::Call(f, Box::new(arg))));
            }
        }
        if chance(self.rng, 0.55)
            && let Some(w) = self.wake_val(&sc)
        {
            body.push(w);
        }
        if parent.is_none() {
            if chance(self.rng, 0.35)
                && let Some(nt) = self.nested_trig(&sc)
            {
                body.push(nt);
            }
            if chance(self.rng, 0.3)
                && let Some(fr) = self.fresh_in_on(&sc)
            {
                body.push(fr);
            }
        }
        let tail = self.value(&sc, 2);
        if parent.is_none() && chance(self.rng, 0.8) {
            let extra = match self.rng.below(4) {
                0 => S::FreshEvent(self.rng.below(STATES), chance(self.rng, 0.5)),
                1 => S::ArmZeroCall(self.rng.below(STATES)),
                2 => S::LateRef(self.rng.below(STATES), chance(self.rng, 0.5)),
                _ => S::LiveRefire(self.rng.below(STATES), chance(self.rng, 0.5)),
            };
            body.insert(0, extra);
        }
        if parent.is_none() && chance(self.rng, 0.85) {
            let extra = match self.rng.below(4) {
                0 => S::ArmZeroCallVal(self.rng.below(STATES)),
                1 => S::OuterLiveRef(self.rng.below(STATES)),
                2 => S::WakeIndexPlace(self.rng.below(STATES)),
                _ => S::SeqInOn(self.rng.below(STATES), chance(self.rng, 0.5)),
            };
            body.insert(0, extra);
        }
        Block { clock, alias_rs: parent.is_none(), body, tail }
    }
}

fn pat(p: &Pat) -> String {
    match p {
        Pat::Lit(n) => n.to_string(),
        Pat::Bind(n) => n.clone(),
        Pat::Wild => "_".to_string(),
    }
}

fn arm(p: &Pat, guard: Option<String>, body: String) -> String {
    match guard {
        Some(g) => format!("{} if {g} => {body}", pat(p)),
        None => format!("{} => {body}", pat(p)),
    }
}

fn arm_body(stmts: Vec<String>) -> String {
    match stmts.len() {
        0 => "never()".to_string(),
        1 => stmts.into_iter().next().unwrap(),
        _ => format!("{{ {} }}", stmts.join("; ")),
    }
}

/// The block as written, over one side's state.
#[derive(Clone, Copy)]
struct On {
    side: char,
    /// How it reads through `r`.
    deref: &'static str,
}

impl On {
    fn wake_arm(self, w: &WakeArm) -> String {
        match w {
            WakeArm::Deref => self.deref.to_string(),
            WakeArm::Borrow => "{ let p = &x; *p }".to_string(),
            WakeArm::CallBorrow => "{ let rd = |p: &i64| *p; rd(&x) }".to_string(),
            WakeArm::MapBorrow => "array::map([&x], |p| *p)[0]$".to_string(),
            WakeArm::ByRefDeref => "{ let rd = |p: &i64| *p; rd(&(*rs).v) }".to_string(),
            WakeArm::IndexPlace => "{ let row = &rows2[c % 2]; *row }".to_string(),
            WakeArm::ZeroLam(z) => format!("{{ let u = {z}(); u }}"),
            WakeArm::DefaultCall(gd, lit) => format!("{gd}({lit})"),
        }
    }

    fn e(self, e: &E) -> String {
        match e {
            E::Lit(n) => n.to_string(),
            E::Outer(v) | E::Own(v) => v.clone(),
            E::State(i) => format!("{}{i}", self.side),
            E::Live(v) => format!("live({v})"),
            E::Deref => self.deref.to_string(),
            E::ByRefDeref => "{ let rd = |p: &i64| *p; rd(&(*rs).v) }".to_string(),
            E::MovingAlias => "(*rq).v".to_string(),
            E::Bin(a, op, b) => format!("({} {op} {})", self.e(a), self.e(b)),
            E::Call(f, a) => format!("{f}({})", self.e(a)),
            E::Call0(z) => format!("{z}()"),
            E::CallDef(gd, a) => format!("{gd}({})", self.e(a)),
            E::Hof(f, a) => format!("hof_a({f}, {})", self.e(a)),
            E::Call2(a, b) => format!("h2({}, {})", self.e(a), self.e(b)),
            E::Sel(s, arms) => {
                let arms: Vec<String> = arms
                    .iter()
                    .map(|(p, g, x)| arm(p, g.as_ref().map(|g| self.e(g)), self.e(x)))
                    .collect();
                format!("select {} {{ {} }}", self.e(s), arms.join(", "))
            }
            E::Blk(n, v, x) => format!("{{ let {n} = {}; {} }}", self.e(v), self.e(x)),
        }
    }

    fn s(self, s: &S) -> String {
        let a = self.side;
        match s {
            S::Write(i, e) => format!("{a}{i} <- {}", self.e(e)),
            S::Let(n, e) => format!("let {n} = {}", self.e(e)),
            S::Lam(g, q, e) => format!("let {g} = |{q}: i64| {}", self.e(e)),
            S::Lam0(z, e) => format!("let {z} = || {}", self.e(e)),
            S::LamDef(gd, q, e) => {
                format!("let {gd} = |#d = {}, {q}: i64| (d + {})", self.deref, self.e(e))
            }
            S::Writer(w, q, i, e) => {
                format!("let {w} = |{q}: i64| {a}{i} <- {}", self.e(e))
            }
            S::Do(w, e) => format!("{w}({})", self.e(e)),
            S::Sel(sc, arms) => {
                let arms: Vec<String> = arms
                    .iter()
                    .map(|(p, g, body)| {
                        let body = arm_body(body.iter().map(|s| self.s(s)).collect());
                        arm(p, g.as_ref().map(|g| self.e(g)), body)
                    })
                    .collect();
                format!("select {} {{ {} }}", self.e(sc), arms.join(", "))
            }
            S::WakeVal(i, arms) => format!(
                "{a}{i} <- select (live(y) % 3) {{ 0 => {}, 1 => {}, _ => {} }}",
                self.wake_arm(&arms[0]),
                self.wake_arm(&arms[1]),
                self.wake_arm(&arms[2]),
            ),
            S::NestedTrig(i) => format!(
                "{a}{i} <- {{ let rd_t = |_: i64| {}; \
                 let ft = |_: i64| on let tv = rd_t(0) {{ tv }}; ft(live(y)) }}",
                self.deref,
            ),
            S::FreshInOn(i) => {
                format!("{a}{i} <- {{ let rd_f = |p: &i64| *p; fresh j {{ rd_f(&x) }} }}")
            }
            S::FreshEvent(i, false) => format!(
                "{a}{i} <- {{ let rfe = |p: &i64| *p; fresh let fv = rfe(&x) {{ fv }} }}"
            ),
            S::FreshEvent(i, true) => format!(
                "{a}{i} <- {{ let rfe = |_: i64| {}; fresh let fv = rfe(live(y)) {{ fv }} }}",
                self.deref
            ),
            S::ArmZeroCall(i) => {
                format!("select (x % 2) {{ 0 => {a}{i} <- live0(), _ => {a}{i} <- 0 }}")
            }
            S::ArmZeroCallVal(i) => {
                format!("{a}{i} <- select (x % 2) {{ 0 => live0(), _ => 0 }}")
            }
            S::OuterLiveRef(i) => {
                format!(
                    "{{ let f_lr = |q: i64| q + *(live(rk)); on j {{ {a}{i} <- f_lr(0) }} }}"
                )
            }
            S::WakeIndexPlace(i) => format!(
                "select (live(y) % 2) {{ 0 => {{ let row = &rows2[c % 2]; {a}{i} <- *row }}, _ => never() }}"
            ),
            S::SeqInOn(i, use_k) => {
                let trig = if *use_k { "k" } else { "j" };
                format!(
                    "{{ let sq_f = |_: i64| {{ let sv = {} + x; late_val(sv) }}; \
                     {a}{i} <- seq {trig} {{ let s1 = sq_f(0); s1 + 1 }} }}",
                    self.deref,
                )
            }
            S::LateRef(i, false) => format!(
                "{a}{i} <- {{ let ql = late_ref(r); select 1 {{ 1 => *ql, _ => 0 }} }}"
            ),
            S::LateRef(i, true) => format!(
                "{a}{i} <- {{ let ql = late_ref(r); let rl = |_: i64| *ql; rl(0) }}"
            ),
            S::LiveRefire(i, false) => format!(
                "{a}{i} <- {{ let qf = live(y) ~ &x; select 1 {{ 1 => *qf, _ => 0 }} }}"
            ),
            S::LiveRefire(i, true) => format!(
                "{a}{i} <- {{ let qf = live(y) ~ &x; let rf = |_: i64| *qf; rf(0) }}"
            ),
            S::On(None, b) => self.block(b),
            S::On(Some(n), b) => format!("let {n} = {}", self.block(b)),
            S::Untaken(kind, i, e) => {
                let dead = match kind {
                    UntakenKind::ZeroCall => {
                        format!("{{ let u = boom{a}(); {a}{i} <- u }}")
                    }
                    UntakenKind::QopCast => {
                        format!("{{ let u = cast<i64>(\"bad\")?; {a}{i} <- u }}")
                    }
                    UntakenKind::DivZero => format!("{{ let u = 1 / 0; {a}{i} <- u }}"),
                    UntakenKind::MutConst => {
                        format!("{{ let mr = &mut 0; *mr <- 7; {a}{i} <- *mr }}")
                    }
                };
                format!(
                    "select flg {{ true => {dead}, false => {a}{i} <- {} }}",
                    self.e(e)
                )
            }
        }
    }

    fn block(self, b: &Block) -> String {
        let head = match &b.clock {
            Clock::Name(n) => n.clone(),
            Clock::Expr(e) => e.clone(),
            Clock::Let(p, e) => format!("let {p} = {e}"),
        };
        let mut body: Vec<String> =
            Vec::with_capacity(b.body.len() + usize::from(b.alias_rs));
        if b.alias_rs {
            body.push("let rq = rs".to_string());
        }
        body.extend(b.body.iter().map(|s| self.s(s)));
        format!("on {head} {{ {}; {} }}", body.join("; "), self.e(&b.tail))
    }
}

/// Whether anything in `e` fires once the event's rule is applied to it: a
/// call, a select and a block always hold something the event fires.
fn fires(e: &E) -> bool {
    match e {
        E::Lit(_) => false,
        E::Bin(a, _, b) => fires(a) || fires(b),
        _ => true,
    }
}

#[derive(Clone, Copy)]
enum LamCtx<'a> {
    One(&'a str, &'a str),
    Zero(&'a str),
}

impl LamCtx<'_> {
    fn trigger(self) -> String {
        match self {
            Self::One(q, cp) => format!("({q}, {cp})"),
            Self::Zero(cp) => cp.to_string(),
        }
    }

    fn pulse(self) -> String {
        match self {
            Self::One(q, cp) => format!("(({q}, {cp}) ~! null)"),
            Self::Zero(cp) => cp.to_string(),
        }
    }
}

/// One block as its rule says it stands: a clock, a strict sample of
/// every outer binding its text reads and of every constant the event
/// fires, and the body over those.
struct Hand<'a> {
    clock: String,
    id: usize,
    samples: Vec<(String, String)>,
    fault: Fault,
    ids: &'a mut usize,
    /// Defining block's `r_at<id>` for each `LamDef` in scope.
    def_r: BTreeMap<String, String>,
    /// Lambdas defined in an enclosing block (for `Fault::OuterClock`).
    outer_fns: BTreeSet<String>,
    /// Enclosing block's pulse (for `Fault::OuterClock`).
    outer_pulse: Option<String>,
    /// Counter for unique waking-arm locals.
    wakes: usize,
}

impl Hand<'_> {
    fn sample(&mut self, name: String, of: String) -> String {
        if !self.samples.iter().any(|(n, _)| *n == name) {
            self.samples.push((name.clone(), of))
        }
        name
    }

    fn pulse(&mut self) -> String {
        self.sample(format!("p_at{}", self.id), "null".into())
    }

    fn call_pulse(&mut self, callee: &str) -> String {
        if self.fault == Fault::OuterClock
            && self.outer_fns.contains(callee)
            && let Some(op) = &self.outer_pulse
        {
            return op.clone();
        }
        self.pulse()
    }

    fn at(&mut self, v: &str) -> String {
        self.sample(format!("{v}_at{}", self.id), v.to_string())
    }

    fn fired(&mut self, e: &E, s: String) -> String {
        if fires(e) || self.fault == Fault::NoRoot {
            return s;
        }
        if self.fault == Fault::InPlace {
            return format!("({} ~! {s})", self.clock);
        }
        self.sample(format!("lit{}_at{}", self.samples.len(), self.id), s)
    }

    fn root(&mut self, e: &E) -> String {
        let s = self.e(e, None);
        self.fired(e, s)
    }

    fn call(&mut self, f: &str, arg: &E, param: Option<LamCtx<'_>>) -> String {
        let s = self.e(arg, param);
        if f == "h" {
            return match param {
                Some(_) => format!("{f}({s})"),
                None => format!("{f}({})", self.fired(arg, s)),
            };
        }
        match param {
            Some(ctx) => format!("{f}({}, {s})", ctx.pulse()),
            None => {
                let p = self.call_pulse(f);
                format!("{f}({p}, {})", self.fired(arg, s))
            }
        }
    }

    fn wake_arm(
        &mut self,
        w: &WakeArm,
        wp: &str,
        p: &str,
        ev: &str,
        woke: &str,
    ) -> String {
        match w {
            WakeArm::Deref
            | WakeArm::Borrow
            | WakeArm::CallBorrow
            | WakeArm::MapBorrow => {
                if self.fault == Fault::LiveOuter {
                    "*r".to_string()
                } else {
                    let r = self.at("r");
                    format!("({wp} ~! *{r})")
                }
            }
            WakeArm::ByRefDeref => {
                if self.fault == Fault::LiveOuter {
                    "(*rs).v".to_string()
                } else {
                    let rs = self.at("rs");
                    format!("({wp} ~! (*{rs}).v)")
                }
            }
            WakeArm::IndexPlace => {
                if self.fault == Fault::LiveOuter {
                    "rows2[c % 2]$".to_string()
                } else {
                    let c_at = self.at("c");
                    format!("({wp} ~! rows2[{c_at} % 2]$)")
                }
            }
            WakeArm::ZeroLam(z) => {
                if self.fault == Fault::OuterClock
                    && self.outer_fns.contains(z)
                    && let Some(op) = &self.outer_pulse
                {
                    format!("{z}({op})")
                } else {
                    format!("({wp} ~! {z}(({wp} ~! null)))")
                }
            }
            WakeArm::DefaultCall(gd, lit) => {
                let arg = self.fired(&E::Lit(*lit), lit.to_string());
                if self.fault == Fault::LiveOuter {
                    format!("{gd}(#d: *r, {arg})")
                } else {
                    let r_def =
                        self.def_r.get(gd).cloned().unwrap_or_else(|| self.at("r"));
                    let trig = if self.fault == Fault::StaleWake {
                        format!("({p}, any({p}, {r_def}))")
                    } else {
                        format!("({p}, any({ev}, {woke}, {r_def}))")
                    };
                    format!("{gd}(#d: ({trig} ~! *{r_def}), {arg})")
                }
            }
        }
    }

    fn e(&mut self, e: &E, param: Option<LamCtx<'_>>) -> String {
        match e {
            E::Lit(n) => n.to_string(),
            E::Outer(v) if self.fault == Fault::LiveOuter => v.clone(),
            E::Outer(v) => self.at(v),
            E::State(i) => self.at(&format!("b{i}")),
            E::Own(v) | E::Live(v) => v.clone(),
            E::Deref if self.fault == Fault::LiveOuter => "*r".to_string(),
            E::Deref => {
                let r = self.at("r");
                match param {
                    Some(ctx) => {
                        let cp = ctx.pulse();
                        if self.fault == Fault::OuterClock {
                            format!("({cp} ~! *{r})")
                        } else {
                            let t = ctx.trigger();
                            format!("(({cp}, any({t}, {r})) ~! *{r})")
                        }
                    }
                    None => self.sample(format!("rd_at{}", self.id), format!("*{r}")),
                }
            }
            E::ByRefDeref if self.fault == Fault::LiveOuter => "(*rs).v".to_string(),
            E::ByRefDeref => {
                let rs = self.at("rs");
                match param {
                    Some(ctx) => {
                        let cp = ctx.pulse();
                        if self.fault == Fault::OuterClock {
                            format!("({cp} ~! (*{rs}).v)")
                        } else {
                            let t = ctx.trigger();
                            format!(
                                "(({cp}, any({t}, uniq((({rs}, any({t}, {rs})) ~! rs_idx)))) ~! (*{rs}).v)"
                            )
                        }
                    }
                    None => {
                        self.sample(format!("rsd_at{}", self.id), format!("(*{rs}).v"))
                    }
                }
            }
            E::MovingAlias if self.fault == Fault::LiveOuter => "(*rs).v".to_string(),
            E::MovingAlias => {
                let rs = self.at("rs");
                match param {
                    Some(ctx) => {
                        let cp = ctx.pulse();
                        if self.fault == Fault::OuterClock {
                            format!("({cp} ~! (*{rs}).v)")
                        } else {
                            let t = ctx.trigger();
                            format!("(({cp}, any({t}, {rs})) ~! (*{rs}).v)")
                        }
                    }
                    None => {
                        self.sample(format!("rsd_at{}", self.id), format!("(*{rs}).v"))
                    }
                }
            }
            E::Bin(a, op, b) => {
                format!("({} {op} {})", self.e(a, param), self.e(b, param))
            }
            E::Call(f, a) => self.call(f, a, param),
            E::Call0(z) => match param {
                Some(ctx) => format!("{z}({})", ctx.pulse()),
                None => {
                    let p = self.call_pulse(z);
                    if self.fault == Fault::OuterClock && self.outer_fns.contains(z) {
                        format!("{z}({p})")
                    } else {
                        format!("({p} ~! {z}({p}))")
                    }
                }
            },
            E::CallDef(gd, a) => {
                let r_def = self.def_r.get(gd).cloned().unwrap_or_else(|| self.at("r"));
                let sa = self.e(a, param);
                match param {
                    Some(ctx) => {
                        if self.fault == Fault::LiveOuter {
                            format!("{gd}(#d: *r, {sa})")
                        } else if self.fault == Fault::OuterClock {
                            let cp = ctx.pulse();
                            format!("{gd}(#d: ({cp} ~! *{r_def}), {sa})")
                        } else {
                            let cp = ctx.pulse();
                            format!(
                                "{{ let cda = {sa}; {gd}(#d: (({cp}, any({cp}, cda, {r_def})) ~! *{r_def}), cda) }}"
                            )
                        }
                    }
                    None => {
                        let fa = self.fired(a, sa);
                        if self.fault == Fault::LiveOuter {
                            format!("{gd}(#d: *r, {fa})")
                        } else if self.fault == Fault::OuterClock {
                            let p = self.call_pulse(gd);
                            format!("{gd}(#d: ({p} ~! *{r_def}), {fa})")
                        } else {
                            let p = self.call_pulse(gd);
                            format!(
                                "{{ let cda = {fa}; {gd}(#d: (({p}, any({p}, cda, {r_def})) ~! *{r_def}), cda) }}"
                            )
                        }
                    }
                }
            }
            E::Hof(f, a) => {
                let sa = self.e(a, param);
                match param {
                    Some(ctx) => format!("hof_b({}, {f}, {sa})", ctx.pulse()),
                    None => {
                        let p = self.call_pulse(f);
                        format!("hof_b({p}, {f}, {})", self.fired(a, sa))
                    }
                }
            }
            E::Call2(a, b) => {
                let (sa, sb) = (self.e(a, param), self.e(b, param));
                // the fault leaves a constant bare beside an argument that fires
                let bare = self.fault == Fault::BareArg && (fires(a) || fires(b));
                match param.is_some() || bare {
                    true => format!("h2({sa}, {sb})"),
                    false => {
                        let (sa, sb) = (self.fired(a, sa), self.fired(b, sb));
                        format!("h2({sa}, {sb})")
                    }
                }
            }
            E::Sel(s, arms) => {
                let s = match param {
                    Some(_) => self.e(s, param),
                    None => self.root(s),
                };
                let arms: Vec<String> = arms
                    .iter()
                    .map(|(p, g, x)| {
                        let g = g.as_ref().map(|g| self.e(g, param));
                        arm(p, g, self.e(x, param))
                    })
                    .collect();
                format!("select {s} {{ {} }}", arms.join(", "))
            }
            E::Blk(n, v, x) => match param {
                Some(_) => {
                    format!("{{ let {n} = {}; {} }}", self.e(v, param), self.e(x, param))
                }
                None => format!("{{ let {n} = {}; {} }}", self.root(v), self.root(x)),
            },
        }
    }

    fn s(&mut self, s: &S) -> String {
        match s {
            S::Write(i, e) => format!("b{i} <- {}", self.root(e)),
            S::Let(n, e) => format!("let {n} = {}", self.root(e)),
            S::Lam(g, q, e) => {
                let cp = format!("cp_{g}");
                format!(
                    "let {g} = |{cp}: null, {q}: i64| {}",
                    self.e(e, Some(LamCtx::One(q, &cp)))
                )
            }
            S::Lam0(z, e) => {
                let cp = format!("cp_{z}");
                format!("let {z} = |{cp}: null| {}", self.e(e, Some(LamCtx::Zero(&cp))))
            }
            S::LamDef(gd, q, e) => {
                let r = self.at("r");
                self.def_r.insert(gd.clone(), r);
                let cp = format!("cp_{gd}");
                format!(
                    "let {gd} = |#d: i64 = 0, {q}: i64| (d + {})",
                    self.e(e, Some(LamCtx::One(q, &cp)))
                )
            }
            S::Writer(w, q, i, e) => {
                let cp = format!("cp_{w}");
                format!(
                    "let {w} = |{cp}: null, {q}: i64| b{i} <- {}",
                    self.e(e, Some(LamCtx::One(q, &cp)))
                )
            }
            S::Do(w, e) => self.call(w, e, None),
            S::Sel(sc, arms) => {
                let sc = self.root(sc);
                let arms: Vec<String> = arms
                    .iter()
                    .map(|(p, g, body)| {
                        let g = g.as_ref().map(|g| self.e(g, None));
                        arm(p, g, arm_body(body.iter().map(|s| self.s(s)).collect()))
                    })
                    .collect();
                format!("select {sc} {{ {} }}", arms.join(", "))
            }
            S::WakeVal(i, arms) => {
                self.wakes += 1;
                let wn = self.wakes;
                let id = self.id;
                let p = self.pulse();
                let ev = self.clock.clone();
                let woke = format!("wk{id}_{wn}");
                let wp = if self.fault == Fault::StaleWake {
                    p.clone()
                } else {
                    format!("({p}, any({ev}, {woke}))")
                };
                let a0 = self.wake_arm(&arms[0], &wp, &p, &ev, &woke);
                let a1 = self.wake_arm(&arms[1], &wp, &p, &ev, &woke);
                let a2 = self.wake_arm(&arms[2], &wp, &p, &ev, &woke);
                format!(
                    "b{i} <- {{ let sw{id}_{wn} = y % 3; \
                     let aw{id}_{wn} = select sw{id}_{wn} {{ 0 => 0, 1 => 1, _ => 2 }}; \
                     let {woke} = uniq(aw{id}_{wn}); \
                     select sw{id}_{wn} {{ 0 => {a0}, 1 => {a1}, _ => {a2} }} }}"
                )
            }
            S::NestedTrig(i) => {
                if self.fault == Fault::LiveOuter {
                    format!("b{i} <- *r")
                } else {
                    let p = self.pulse();
                    let ev = self.clock.clone();
                    let r = self.at("r");
                    format!("b{i} <- (({p}, any({ev}, y)) ~! *{r})")
                }
            }
            S::FreshInOn(i) => format!("b{i} <- fresh j {{ *(&x) }}"),
            S::FreshEvent(i, false) => {
                if self.fault == Fault::LiveOuter {
                    format!("b{i} <- fresh let fv = *r {{ fv }}")
                } else {
                    let p = self.pulse();
                    let r = self.at("r");
                    format!(
                        "b{i} <- {{ let fve = ({p} ~! *{r}); fresh let fv = fve {{ fv }} }}"
                    )
                }
            }
            S::FreshEvent(i, true) => {
                if self.fault == Fault::LiveOuter {
                    format!("b{i} <- fresh let fv = *r {{ fv }}")
                } else {
                    let p = self.pulse();
                    let r = self.at("r");
                    format!(
                        "b{i} <- {{ let fve = (({p}, any({p}, y)) ~! *{r}); fresh let fv = fve {{ fv }} }}"
                    )
                }
            }
            S::ArmZeroCall(i) => {
                let x_at = self.at("x");
                let zero = self.fired(&E::Lit(0), "0".to_string());
                let clk = self.clock.clone();
                format!(
                    "select ({x_at} % 2) {{ 0 => b{i} <- ({clk} ~! live0()), _ => b{i} <- {zero} }}"
                )
            }
            S::ArmZeroCallVal(i) => {
                let x_at = self.at("x");
                let zero = self.fired(&E::Lit(0), "0".to_string());
                let clk = self.clock.clone();
                format!(
                    "b{i} <- select ({x_at} % 2) {{ 0 => ({clk} ~! live0()), _ => {zero} }}"
                )
            }
            S::OuterLiveRef(i) => {
                format!(
                    "{{ let ev_j = j; let pj = ev_j ~! null; \
                     b{i} <- ((pj, any(pj, rk)) ~! *rk) }}"
                )
            }
            S::WakeIndexPlace(i) => {
                let p = self.pulse();
                let c_at = self.at("c");
                format!(
                    "select (y % 2) {{ 0 => b{i} <- ({p} ~! rows2[{c_at} % 2]$), _ => never() }}"
                )
            }
            S::SeqInOn(i, use_k) => {
                let r_at = self.at("r");
                let x_at = self.at("x");
                let trig = if *use_k { "k" } else { "j" };
                format!(
                    "{{ let sq_f = |cp: null, _: i64| {{ let sv = ((cp, any(cp, {r_at})) ~! *{r_at}) + {x_at}; late_val(sv) }}; \
                     b{i} <- seq {trig} {{ let s1 = sq_f(null, 0); s1 + 1 }} }}"
                )
            }
            S::LateRef(i, _) => {
                let p = self.pulse();
                let r = self.at("r");
                format!(
                    "b{i} <- {{ let ql = late_ref({r}); (({p}, any({p}, ql)) ~! *ql) }}"
                )
            }
            S::LiveRefire(i, _) => {
                let p = self.pulse();
                format!("b{i} <- {{ let qf = y ~ &x; (({p}, any({p}, qf)) ~! *qf) }}")
            }
            S::On(None, b) => {
                let mut outer_fns = self.outer_fns.clone();
                for name in self.def_r.keys() {
                    outer_fns.insert(name.clone());
                }
                let op = self.pulse();
                hand_block(b, self.fault, self.ids, &self.def_r, &outer_fns, Some(op))
            }
            S::On(Some(n), b) => {
                let mut outer_fns = self.outer_fns.clone();
                for name in self.def_r.keys() {
                    outer_fns.insert(name.clone());
                }
                let op = self.pulse();
                format!(
                    "let {n} = {}",
                    hand_block(
                        b,
                        self.fault,
                        self.ids,
                        &self.def_r,
                        &outer_fns,
                        Some(op)
                    )
                )
            }
            S::Untaken(kind, i, e) => {
                let flg = self.at("flg");
                let clk = self.clock.clone();
                let dead = if self.fault == Fault::HoistUntaken {
                    let expr = match kind {
                        UntakenKind::ZeroCall => "boomb()",
                        UntakenKind::QopCast => "cast<i64>(\"bad\")?",
                        UntakenKind::DivZero => "(1 / 0)",
                        UntakenKind::MutConst => "(&mut 0)",
                    };
                    let u = self.sample(
                        format!("uh{}_at{}", self.samples.len(), self.id),
                        expr.to_string(),
                    );
                    match kind {
                        UntakenKind::MutConst => {
                            format!("{{ *{u} <- 7; b{i} <- *{u} }}")
                        }
                        _ => format!("b{i} <- {u}"),
                    }
                } else {
                    match kind {
                        UntakenKind::ZeroCall => {
                            format!("{{ let u = {clk} ~! boomb(); b{i} <- u }}")
                        }
                        UntakenKind::QopCast => {
                            format!(
                                "{{ let u = {clk} ~! cast<i64>(\"bad\")?; b{i} <- u }}"
                            )
                        }
                        UntakenKind::DivZero => {
                            format!("{{ let u = {clk} ~! (1 / 0); b{i} <- u }}")
                        }
                        UntakenKind::MutConst => {
                            format!(
                                "{{ let mr = {clk} ~! (&mut 0); *mr <- 7; b{i} <- *mr }}"
                            )
                        }
                    }
                };
                format!(
                    "select {flg} {{ true => {dead}, false => b{i} <- {} }}",
                    self.root(e)
                )
            }
        }
    }
}

fn hand_block(
    b: &Block,
    fault: Fault,
    ids: &mut usize,
    def_r: &BTreeMap<String, String>,
    outer_fns: &BTreeSet<String>,
    outer_pulse: Option<String>,
) -> String {
    *ids += 1;
    let id = *ids;
    let clock = format!("ev{id}");
    let mut outer_fns = outer_fns.clone();
    let mut h = Hand {
        clock: clock.clone(),
        id,
        samples: Vec::new(),
        fault,
        ids,
        def_r: def_r.clone(),
        outer_fns: outer_fns.clone(),
        outer_pulse,
        wakes: 0,
    };
    let mut body = Vec::with_capacity(b.body.len());
    for stmt in &b.body {
        match stmt {
            S::Lam(n, ..) | S::Lam0(n, ..) | S::LamDef(n, ..) | S::Writer(n, ..) => {
                outer_fns.insert(n.clone());
            }
            _ => (),
        }
        let s = match stmt {
            S::On(bind, inner) => {
                let op = h.pulse();
                let rendered =
                    hand_block(inner, h.fault, h.ids, &h.def_r, &outer_fns, Some(op));
                match bind {
                    Some(n) => format!("let {n} = {rendered}"),
                    None => rendered,
                }
            }
            _ => h.s(stmt),
        };
        body.push(s);
    }
    let tail = h.root(&b.tail);
    let mut out = String::from("{ ");
    let _ = match &b.clock {
        Clock::Name(e) | Clock::Expr(e) => write!(out, "let {clock} = {e}; "),
        Clock::Let(p, e) => {
            write!(out, "let {clock} = {e}; let {p} = {clock} ~! {clock}; ")
        }
    };
    for (name, of) in &h.samples {
        let _ = write!(out, "let {name} = {clock} ~! {of}; ");
    }
    for s in body {
        let _ = write!(out, "{s}; ");
    }
    let _ = write!(out, "{tail} }}");
    out
}

/// An event: the cycles of the clock `c` it fires in, by period or by
/// name, two in a row among them.
fn event(rng: &mut Rng, end: usize) -> String {
    if chance(rng, 0.5) {
        let p = 2 + rng.below(4);
        return format!("select c % {p} {{ {} => c, _ => never() }}", rng.below(p));
    }
    let mut at = BTreeSet::new();
    for _ in 0..3 + rng.below(4) {
        let s = 1 + rng.below(end - 3);
        at.insert(s);
        if chance(rng, 0.3) {
            at.insert(s + 1);
        }
    }
    let arms: String = at.iter().map(|s| format!("{s} => c, ")).collect();
    format!("select c {{ {arms}_ => never() }}")
}

// CR claude for claude: [test-gap/low] `on_twin` now finds (rev1229-07) to (rev1229-10)
// on the commit that had them, but draws none of the shapes that go wrong now: a lambda
// called outside its block, a live reference in an outer block's lambda, a `&rows[i]`
// in an arm that wakes, a call with no argument as an arm's value, and a `seq` inside
// an `on`. See (rev1230-04), (rev1230-11) and (rev1230-13). (rev1230-23)
// 2026-12-29 gemini: Added all five missing shapes to
// graphix-fuzz/src/generate/on_twin.rs (escaped lambdas called outside their block
// incl. same-cycle calls, live reference in an outer on-block lambda called in a nested
// on, &rows[i] in a waking arm in both statement and value positions, zero-arg call as
// an arm value, and seq inside on) and updated the Hand oracle for quiet outer samples.
// Pinned by on_twin_shapes_are_drawn,
// on_twin_independent_oracle_covers_wakes_and_nested_clocks, and a 300-seed
// on_twin_soak_300_seeds soak (0 divergences).
// 2026-12-29 claude: The five shapes are drawn. The faults of this round are not: a
// function of the block called in a `seq` step, `|| x` and `|_| x` over a block's local,
// a fold or map callback that reads one, `live(local)` in a nested `on`'s lambda, a
// local made by a call, and a call with no argument in a guard. See (rev1231-04) and
// (rev1229-07).
pub(crate) fn gen_on_twin_faulty(rng: &mut Rng, fault: Fault) -> String {
    let end = 20 + rng.below(20);
    let k = event(rng, end);
    let j = event(rng, end);
    let late = 2 + rng.below(end / 2);
    let naming = match fault {
        Fault::None => chance(rng, 0.25),
        fault => fault == Fault::LiveNamed,
    };
    let block = Gen { rng, next: 0, naming }.block(None, 1);
    let on = On { side: 'a', deref: "*r" }.block(&block);
    let hand = match (naming, fault) {
        (false, _) => {
            hand_block(&block, fault, &mut 0, &BTreeMap::new(), &BTreeSet::new(), None)
        }
        (true, Fault::LiveNamed) => On { side: 'b', deref: "live(*r)" }.block(&block),
        (true, _) => On { side: 'b', deref: "{ let rr = r; *rr }" }.block(&block),
    };
    let escaped = chance(rng, 0.55).then(|| (rng.below(STATES), chance(rng, 0.5)));
    let (esc_a, esc_b) = match escaped {
        None => (String::new(), String::new()),
        Some((i, true)) => {
            let a = format!(
                "let esc_f = once(on k {{ |p: &i64| *p }}); a{i} <- esc_f(any(k, j) ~ &y); "
            );
            let b = if naming {
                format!(
                    "let esc_f = once(on k {{ |p: &i64| {{ let pp = p; *pp }} }}); b{i} <- esc_f(any(k, j) ~ &y); "
                )
            } else {
                format!(
                    "let esc_f = once(k ~! (|p: &i64| *p)); b{i} <- esc_f(any(k, j) ~ &y); "
                )
            };
            (a, b)
        }
        Some((i, false)) => {
            let a = format!(
                "let esc_g = once(on k {{ |q: i64| q + *ry }}); a{i} <- esc_g(j ~ 0); "
            );
            let b = if naming {
                format!(
                    "let esc_g = once(on k {{ |q: i64| {{ let qq = ry; q + *qq }} }}); b{i} <- esc_g(j ~ 0); "
                )
            } else {
                format!(
                    "let ry_esc = k ~! ry; let esc_g = once(k ~! (|q: i64| q + *ry_esc)); b{i} <- esc_g(j ~ 0); "
                )
            };
            (a, b)
        }
    };
    let mut code = format!(
        "{{
  let mut c = 0;
  c <- select c < {end} {{ true => c + 1, false => never() }};
  let k = {k};
  let j = {j};
  let x = c * 3 - 1;
  let mut y = 0;
  y <- select c % 4 {{ 0 => c, _ => never() }};
  let late = select c >= {late} {{ true => c - {late}, false => never() }};
  let r = &x;
  let ry = &y;
  let rk = any(k, y) ~ &x;
  let rows = [{{ v: x }}, {{ v: x + 1 }}];
  let rows2 = [x, x + 1];
  let rs = &rows[c % 2];
  let rs_idx = c % 2;
  let h = |q: i64| q * 2 + y;
  let h2 = |p: i64, q: i64| p + count(q);
  let hof_a = |cb: fn(i64) -> i64, q: i64| cb(q);
  let hof_b = |cp: null, cb: fn(null, i64) -> i64, q: i64| cb((q, cp) ~! null, q);
  let flg = false;
  let mut ha = 0;
  let mut hb = 0;
  let mut ea = 0;
  let mut eb = 0;
  let booma = || {{ ha <- 1; 99 }};
  let boomb = || {{ hb <- 1; 99 }};
  let live0 = || x + 1;
  let late_ref = |p: &i64| -> &i64 {{ let mut d1 = never(); let mut d2 = never(); d1 <- p; d2 <- d1; d2 }};
  let late_val = |v: i64| -> i64 {{ let mut d1 = never(); d1 <- v; d1 }};
"
    );
    for side in ["a", "b"] {
        for i in 0..STATES {
            let _ = writeln!(code, "  let mut {side}{i} = 0;");
        }
    }
    let _ = writeln!(
        code,
        "  let va = {{ catch(e) ea <- e ~ (ea + 1); {esc_a}{on} }};\n  \
           let vb = {{ catch(e) eb <- e ~ (eb + 1); {esc_b}{hand} }};"
    );
    let mut held = vec!["ha == hb".to_string(), "ea == eb".to_string()];
    for v in (0..STATES).map(|i| i.to_string()).chain(["v".to_string()]) {
        for side in ["a", "b"] {
            let (t, s) = (
                format!("t{side}{v}"),
                match v.as_str() {
                    "v" => format!("v{side}"),
                    i => format!("{side}{i}"),
                },
            );
            let _ = writeln!(
                code,
                "  let mut {t} = 0;\n  {t} <- {s} ~ ({t} * 31 + c * 7 + {s});"
            );
        }
        held.push(format!("ta{v} == tb{v}"));
    }
    let _ = write!(
        code,
        "  let held = {};
  select c {{
    {end} => select held {{ true => `Held, false => `{tag} }},
    _ => never()
  }}
}}",
        held.join(" && "),
        tag = crate::TWIN_TAG,
    );
    let sched =
        Schedule { max_cycles: end as u64 + 64, max_events: 4096, ..Schedule::default() };
    sched.render(&code)
}

/// An on twin: it settles on the tag where the block and the form its
/// rule gives differ in what they write, what they answer, or when.
pub fn gen_on_twin(rng: &mut Rng) -> String {
    gen_on_twin_faulty(rng, Fault::None)
}

#[cfg(test)]
#[path = "on_twin_test.rs"]
mod test;
