//! Metamorphic twin oracle for dynamic module lifecycles
//! ([`crate::TWIN_TAG`]): reloads, rollbacks, whole-load retirement
//! (including walk-pruned constant-arg standing calls placed before/after the
//! module and in collection slots), `sig`-declared vs load-private impls,
//! `sig`-declared abstract types, concurrent live slot instances with
//! slot deletion (unloading without replacement), and nested dynamic modules.
//!
//! Differential engine checks only see disagreements between engines; a bug
//! that breaks both node-walk and JIT identically agrees on the wrong answer.
//! Each program here simulates the exact language semantics in Rust and
//! checks every invariant inside the program, settling on `` `Held `` when
//! every check matches and `` `{TWIN_TAG} `` when any breaks.

use super::{chance, raw_string};
use crate::{mutate::Rng, schedule::Schedule};

/// Synthetic model faults for unit tests proving the twin catches violations.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[cfg_attr(not(test), allow(dead_code))]
pub(crate) enum Fault {
    None,
    /// Expect a retired saved function to keep ticking past reload.
    MissedRetire,
    /// Expect a failed reload to retire the live load.
    FailedReloadRetired,
    /// Expect a `sig`-declared impl call with a constant arg to stay on load 1.
    StaleSigImpl,
    /// Expect a deleted slot's saved function to keep ticking past deletion.
    SlotDeleteMissedRetire,
}

/// Generate one dynamic-module twin program (schedule header + body).
pub fn gen_dyn_twin(rng: &mut Rng) -> String {
    match rng.below(10) {
        0..=5 => gen_reload_retire_twin(rng, Fault::None),
        6..=7 => gen_slot_delete_twin(rng, Fault::None),
        _ => gen_nested_reload_twin(rng, Fault::None),
    }
}

/// One load's parameters in [`gen_reload_retire_twin`].
#[derive(Clone, Copy)]
struct LoadSpec {
    /// Multiplier for `f(x)` (`x * k + add`).
    k: i64,
    /// Constant addend for `f(x)`.
    add: i64,
    /// `sig`-declared `impl Sh for i64` offset (`c + sh_add`).
    sh_add: i64,
    /// Whether `Shared`'s `Eq` answers `true` for `(1, 2)`.
    shared_eq_12: bool,
    /// Tag prefix length for `Shared`'s `Display` (`"vN:[c.0]"`).
    shared_tag: usize,
    /// Whether this load uses a private `Abstract<string>` instead of `Abstract<i64>`.
    str_priv: bool,
}

#[derive(Clone, Copy)]
enum Ev {
    Good(usize),
    Fail(u8),
}

/// Twin family 1: reloads, failed-reload rollbacks, saved-function retirement
/// (before/after/in-map constant-arg teardown, live-arg retirement, late
/// post-retirement caller), `sig`-declared impl + `sig`-declared abstract
/// type across reloads, and load-private undeclared non-core impl isolation.
pub(crate) fn gen_reload_retire_twin(rng: &mut Rng, fault: Fault) -> String {
    let n_loads = 2 + rng.below(2); // 2 or 3 distinct good loads
    let mut loads = Vec::with_capacity(n_loads);
    for i in 0..n_loads {
        loads.push(LoadSpec {
            k: 2 + (i as i64) * 3 + rng.below(3) as i64,
            add: 1 + rng.below(7) as i64,
            sh_add: 10 + (i as i64) * 100 + rng.below(9) as i64,
            shared_eq_12: i % 2 == 0,
            shared_tag: i + 1,
            str_priv: i % 2 == 1,
        });
    }

    // Build a deterministic cycle timeline:
    //   c = 2: initial Good(0)
    //   c = 3: save `saved <- d::f` (lands at c = 4) and `held_s <- d::mk_s(1)`
    //   then 2..=3 spaced reload/fail events, with optional re-save and late spawn
    let mut events: Vec<(i64, Ev)> = vec![(2, Ev::Good(0))];
    let mut save_cycles: Vec<i64> = vec![3];

    let mut cur_c = 6i64;
    // Optional early failed reload while load 0 is live & saved
    if fault == Fault::FailedReloadRetired || chance(rng, 0.7) {
        events.push((cur_c, Ev::Fail(rng.below(3) as u8)));
        cur_c += 3;
    }
    // Good reload to load 1 — retires load 0 and `saved`!
    let retire_cycle = cur_c;
    events.push((retire_cycle, Ev::Good(1)));
    // Spawn a late caller of retired `saved` while `saved` is retired, then
    // clear `late_xs` before `saved` rebinds.
    let late_c = retire_cycle + 1;
    let rebind_cycle = retire_cycle + 4;
    save_cycles.push(rebind_cycle);
    cur_c = rebind_cycle + 3;
    if n_loads > 2 {
        if chance(rng, 0.5) {
            events.push((cur_c, Ev::Fail(rng.below(3) as u8)));
            cur_c += 2;
        }
        events.push((cur_c, Ev::Good(2)));
        cur_c += 3;
    } else if chance(rng, 0.5) {
        events.push((cur_c, Ev::Fail(rng.below(3) as u8)));
        cur_c += 2;
    }
    let end = cur_c + 2;

    // Reference cycle-by-cycle simulator matching Graphix's exact text order:
    //   1. `before = saved(5, rb)` (above `mod d`)
    //   2. `mod d dynamic` (loads/reloads/rolls back on `c`)
    //   3. `after = saved(5, ra)` (below `mod d`)
    //   4. `mapped = array::map([rm0, rm1], |r| saved(5, r))` (below `mod d`)
    //   5. `live = saved(c, rlive)` (below `mod d`)
    //   6. `cur = d::f(c, rcur)` (below `mod d`)
    //   7. `sig_w = wrap(5)` (`wrap -> app -> inner -> Sh::sh`)
    //   8. `shared_check` at sample cycles
    let eval_load = |spec: LoadSpec, x: i64| -> i64 {
        // Private abstract check + load-private impl `PrivH` + load-local trait `LoadTr`
        //   PrivC contributes +10 (i64) or +20 (string)
        //   PrivH(P(x)) contributes x * 2 + 1
        //   LoadTr::lv(0) contributes shared_tag
        //   base contributes x * k + add
        let priv_bonus = if spec.str_priv { 20 } else { 10 };
        x * spec.k + spec.add + priv_bonus + (x * 2 + 1) + spec.shared_tag as i64
    };

    let mut live_load: Option<usize> = None;
    let mut live_gen: usize = 0;
    let mut next_gen: usize = 1;
    let mut saved_slot: Option<(usize, usize)> = None; // (load_idx, gen)
    let mut pending_save: Option<(usize, usize)> = None;
    let mut retired_gens: Vec<usize> = Vec::new();

    let mut ticks_before: i64 = 0;
    let mut ticks_after: i64 = 0;
    let mut ticks_map: i64 = 0;
    let mut pending_before = false;
    let mut pending_after = false;
    let mut pending_map = false;

    let mut want_saved_acc: i64 = 0;
    let mut pending_saved_acc: Option<i64> = None;
    let mut want_live_acc: i64 = 0;
    let mut pending_live_acc: Option<i64> = None;
    let mut want_sig_check: i64 = 0;
    let mut want_shared_check: i64 = 0;

    let check_cycles = [4, retire_cycle + 1, end - 1];

    for t in 0..=end {
        // Land writes from cycle t - 1
        if pending_before {
            ticks_before += 1;
            pending_before = false;
        }
        if pending_after {
            ticks_after += 1;
            pending_after = false;
        }
        if pending_map {
            ticks_map += 1;
            pending_map = false;
        }
        if let Some(v) = pending_saved_acc.take() {
            want_saved_acc = v;
        }
        if let Some(v) = pending_live_acc.take() {
            want_live_acc = v;
        }
        if let Some(ps) = pending_save.take() {
            saved_slot = Some(ps);
        }

        // 1. `before` sits ABOVE `mod d`: sees `saved_slot` before cycle t's reload
        if let Some((_, gid)) = saved_slot {
            let retired = retired_gens.contains(&gid);
            if !retired || fault == Fault::MissedRetire {
                pending_before = true;
            }
        }

        // 2. `mod d` runs on cycle t
        if let Some((_, ev)) = events.iter().find(|(ct, _)| *ct == t) {
            match *ev {
                Ev::Good(idx) => {
                    if live_load.is_some() {
                        retired_gens.push(live_gen);
                    }
                    live_load = Some(idx);
                    live_gen = next_gen;
                    next_gen += 1;
                }
                Ev::Fail(_) => {
                    if fault == Fault::FailedReloadRetired && live_load.is_some() {
                        retired_gens.push(live_gen);
                    }
                }
            }
        }

        // 3-5. `after`, `mapped`, `live` sit BELOW `mod d`: see retirement on cycle t
        if let Some((lidx, gid)) = saved_slot {
            let retired = retired_gens.contains(&gid);
            if !retired || fault == Fault::MissedRetire {
                pending_after = true;
                pending_map = true;
                let v = eval_load(loads[lidx], t);
                pending_saved_acc = Some(want_saved_acc.wrapping_mul(31).wrapping_add(v));
            }
        }

        // 6. `cur = d::f(c, rcur)` follows every good reload
        if let Some(lidx) = live_load {
            let v = eval_load(loads[lidx], t);
            pending_live_acc = Some(want_live_acc.wrapping_mul(31).wrapping_add(v));
        }

        // Record check-cycle snapshots for sig-declared impl and shared abstract
        if check_cycles.contains(&t)
            && let Some(lidx) = live_load
        {
            let sig_idx = if fault == Fault::StaleSigImpl { 0 } else { lidx };
            let sig_val = 5 + loads[sig_idx].sh_add + 5;
            want_sig_check = want_sig_check.wrapping_mul(17).wrapping_add(sig_val);
            let spec = loads[lidx];
            // `"vN:1"` has length 4 for single-digit N (1..=3); `mk_pair(1).1 == 1 + shared_tag`
            let eq_bonus = if spec.shared_eq_12 { 100 } else { 0 };
            let pair_bonus = 1 + spec.shared_tag as i64;
            let sh_val = eq_bonus + (spec.shared_tag as i64) * 10 + 4 + pair_bonus;
            want_shared_check = want_shared_check.wrapping_mul(17).wrapping_add(sh_val);
        }

        // Schedule `saved <- d::f` if `t` is a save cycle (lands at t + 1)
        if save_cycles.contains(&t)
            && let Some(lidx) = live_load
        {
            pending_save = Some((lidx, live_gen));
        }
    }

    // Render each load source
    let render_good = |spec: LoadSpec| -> String {
        let priv_def = if spec.str_priv {
            "type PrivC = Abstract<string>; \
             impl Eq for PrivC { let eq = |a, b| false }; \
             impl Display for PrivC { let fmt = |c| \"S:[c.0]\" }; \
             let priv_b = || select PrivC(\"a\") == PrivC(\"a\") { true => i64:0, false => i64:20 }; "
        } else {
            "type PrivC = Abstract<i64>; \
             impl Eq for PrivC { let eq = |a, b| a.0 == b.0 }; \
             impl Display for PrivC { let fmt = |c| \"I:[c.0]\" }; \
             let priv_b = || select PrivC(i64:1) == PrivC(i64:1) { true => i64:10, false => i64:0 }; "
        };
        let eq_body = if spec.shared_eq_12 { "true" } else { "a.0 == b.0" };
        let body = format!(
            "{priv_def}\
             type Shared = Abstract<i64>; \
             impl Eq for Shared {{ let eq = |a, b| {eq_body} }}; \
             impl Display for Shared {{ let fmt = |s| \"v{tag}:[s.0]\" }}; \
             let mk_s = |x: i64| Shared(x); \
             let mk_pair = |x: i64| -> SharedPair (`Box(Shared(x)), x + i64:{tag}); \
             trait LoadTr {{ val lv: fn(self) -> i64 }}; \
             impl LoadTr for i64 {{ let lv = |z: i64| z + i64:{tag} }}; \
             impl Sh for i64 {{ let sh = |x: i64| x + i64:{sh_add} }}; \
             type PrivP = Abstract<i64>; \
             impl PrivH for PrivP {{ let ph = |p: PrivP| p.0 * i64:2 + i64:1 }}; \
             impl Secret for i64 {{ let sec = |x: i64| x + i64:99 }}; \
             let f = |x: i64, r: &mut i64| -> i64 {{ \
               *r <- c ~ (*r + i64:1); \
               x * i64:{k} + i64:{add} + priv_b() + call_ph(PrivP(x)) + LoadTr::lv(i64:0) \
             }}",
            tag = spec.shared_tag,
            sh_add = spec.sh_add,
            k = spec.k,
            add = spec.add,
        );
        raw_string(&body)
    };
    let render_fail = |kind: u8| -> String {
        let s = match kind {
            0 => "let f = |x: i64, r: &mut i64| (x +",
            1 => "let f = |x: i64, r: &mut i64| nope_missing(x)",
            _ => "let wrong = i64:1",
        };
        raw_string(s)
    };

    let src_arms: String = events
        .iter()
        .map(|(ct, ev)| {
            let s = match *ev {
                Ev::Good(idx) => render_good(loads[idx]),
                Ev::Fail(k) => render_fail(k),
            };
            format!("i64:{ct} => {s}, ")
        })
        .collect();
    let save_arms: String =
        save_cycles.iter().map(|ct| format!("i64:{ct} => c ~ d::f, ")).collect();
    let check_arms_sig: String = check_cycles
        .iter()
        .map(|ct| format!("i64:{ct} => c ~ (sig_chk * i64:17 + sig_val), "))
        .collect();
    let check_arms_sh: String = check_cycles
        .iter()
        .map(|ct| format!("i64:{ct} => c ~ (sh_chk * i64:17 + sh_val), "))
        .collect();
    let probe_c = retire_cycle + 1;

    let code = format!(
        "{{
  let c = i64:0;
  c <- select c < i64:{end} {{ true => c + i64:1, false => never() }};
  trait Sh {{ val sh: fn(self) -> i64 }};
  let inner = |x: Sh| Sh::sh(x);
  let app = |x: Sh| inner(x) + i64:5;
  let wrap = |x: Sh| app(x);
  trait PrivH {{ val ph: fn(self) -> i64 }};
  let call_ph = |x: PrivH| PrivH::ph(x);
  let ticks_before = i64:0;
  let ticks_after = i64:0;
  let ticks_map0 = i64:0;
  let ticks_map1 = i64:0;
  let ticks_live = i64:0;
  let ticks_cur = i64:0;
  let ticks_late = i64:0;
  let rb = &mut ticks_before;
  let ra = &mut ticks_after;
  let rm0 = &mut ticks_map0;
  let rm1 = &mut ticks_map1;
  let rl = &mut ticks_live;
  let rc = &mut ticks_cur;
  let rlate = &mut ticks_late;
  let saved: fn(x: i64, r: &mut i64) -> i64 = never();
  let before_out = saved(i64:5, rb);
  let src: string = select c {{ {src_arms}_ => never() }};
  let st = mod d dynamic {{
    sig {{
      use core;
      use super::{{c, Sh, PrivH, call_ph}};
      trait Secret {{ val sec: fn(self) -> i64 }};
      type SharedPair = (SharedBox, i64);
      type SharedBox = [`Box(Shared), `Empty];
      type Shared;
      impl Eq for Shared;
      impl Display for Shared;
      impl Sh for i64;
      val mk_s: fn(x: i64) -> Shared;
      val mk_pair: fn(x: i64) -> SharedPair;
      val f: fn(x: i64, r: &mut i64) -> i64
    }};
    source src
  }};
  saved <- select c {{ {save_arms}_ => never() }};
  let after_out = saved(i64:5, ra);
  let mapped_out = array::map([rm0, rm1], |r| saved(i64:5, r));
  let live_saved = saved(c, rl);
  let saved_acc = i64:0;
  saved_acc <- live_saved ~ (saved_acc * i64:31 + live_saved);
  let live_cur = d::f(c, rc);
  let live_acc = i64:0;
  live_acc <- live_cur ~ (live_acc * i64:31 + live_cur);
  let late_xs: Array<i64> = never();
  late_xs <- select c {{ i64:{late_c} => [i64:1, i64:2], i64:{rebind_cycle} => [], _ => never() }};
  let late_out = array::map(late_xs, |e| saved(e, rlate));
  let late_fires = i64:0;
  late_fires <- late_out ~ (late_fires + array::len(late_out));
  let s1 = d::mk_s(i64:1);
  let held_s: d::Shared = never();
  held_s <- select c {{ i64:3 => c ~ s1, _ => never() }};
  let sig_val = wrap(i64:5);
  let sig_chk = i64:0;
  sig_chk <- select c {{ {check_arms_sig}_ => never() }};
  let sh_eq = (c ~ held_s) == d::mk_s(c ~ i64:2);
  let sh_pair = d::mk_pair(c ~ i64:1);
  let sh_p = select sh_pair {{ (`Box(_), k) => k, (`Empty, _) => i64:0 }};
  let sh_str = \"[c ~ held_s]\";
  let sh_val = (select sh_eq {{ true => i64:100, false => i64:0 }})
    + (select sh_str {{ \"v1:1\" => i64:14, \"v2:1\" => i64:24, \"v3:1\" => i64:34, _ => i64:0 }})
    + sh_p;
  let sh_chk = i64:0;
  sh_chk <- select c {{ {check_arms_sh}_ => never() }};
  let probe_st = mod probe dynamic {{
    sig {{ use super::d; val p: fn(x: i64) -> i64 }};
    source select c {{ i64:{probe_c} => \"let p = |x: i64| d::Secret::sec(x)\", _ => never() }}
  }};
  let probe_refused = false;
  probe_refused <- select probe_st {{ error as e => e ~ true, null as _ => false }};
  let ok = ticks_before == i64:{ticks_before}
    && ticks_after == i64:{ticks_after}
    && ticks_map0 == i64:{ticks_map}
    && ticks_map1 == i64:{ticks_map}
    && ticks_late == i64:0
    && late_fires == i64:0
    && saved_acc == i64:{want_saved_acc}
    && live_acc == i64:{want_live_acc}
    && sig_chk == i64:{want_sig_check}
    && sh_chk == i64:{want_shared_check}
    && probe_refused;
  let snap = select c {{
    i64:{end} => c ~ (ok, ticks_before, ticks_after, ticks_map0, ticks_map1, ticks_late, late_fires, saved_acc, live_acc, sig_chk, sh_chk, probe_refused),
    _ => never()
  }};
  select snap {{
    (true, _, _, _, _, _, _, _, _, _, _, _) => `Held,
    s => `{tag}(s)
  }}
}}",
        tag = crate::TWIN_TAG,
    );
    let sched = Schedule {
        max_cycles: (end as u64) + 64,
        max_events: 8192,
        ..Schedule::default()
    };
    sched.render(&code)
}

/// Twin family 2: dynamic module inside a growing/shrinking `array::map`
/// slot (concurrent live instances with distinct imports + full module
/// deletion without replacement).
pub(crate) fn gen_slot_delete_twin(rng: &mut Rng, fault: Fault) -> String {
    let c0 = 2 + rng.below(5) as i64;
    let c1 = 3 + rng.below(5) as i64;

    // Timeline:
    //   c = 1: xs = [0] -> slot 0 loads with `use str::len`, f(x) = 3 + x * c0
    //   c = grow_c (3): xs <- [0, 1] (lands at c = 4) -> slot 1 loads with `use array::len`, f(x) = 2 + x * c1
    //   c = save_c (5): save either slot 0 (`delete_all`: shrink to `[]`) or
    //          slot 1 (`delete_one`: shrink to `[0]`), lands at c = 6.
    //   c = del_c (8 or 9): `xs <- shrink_to` (lands at `del_c + 1`), deleting
    //          the saved slot's dynamic module without replacement!
    let grow_c = 3i64;
    let save_c = 5i64;
    let save_lands = save_c + 1;
    let del_c = 8 + rng.below(2) as i64;
    let delete_lands = del_c + 1;
    let late_c = del_c + 2;
    let end = del_c + 5;

    let delete_one = chance(rng, 0.5);
    let (save_idx, shrink_to, saved_base, saved_mul, other_idx, other_base, other_mul) =
        if delete_one {
            (1, "[i64:0]", 2i64, c1, 0, 3i64, c0)
        } else {
            (0, "[]", 3i64, c0, 1, 2i64, c1)
        };

    let mut ticks_before = 0i64;
    let mut ticks_after = 0i64;
    let mut pending_before = false;
    let mut pending_after = false;
    let mut want_saved_acc = 0i64;
    let mut pending_saved_acc: Option<i64> = None;

    for t in 0..=end {
        if pending_before {
            ticks_before += 1;
            pending_before = false;
        }
        if pending_after {
            ticks_after += 1;
            pending_after = false;
        }
        if let Some(v) = pending_saved_acc.take() {
            want_saved_acc = v;
        }
        let alive_before_slots = t >= save_lands
            && (t <= delete_lands || fault == Fault::SlotDeleteMissedRetire);
        let alive_after_slots = t >= save_lands
            && (t < delete_lands || fault == Fault::SlotDeleteMissedRetire);
        if alive_before_slots {
            pending_before = true;
        }
        if alive_after_slots {
            pending_after = true;
            let v = saved_base + t * saved_mul;
            pending_saved_acc = Some(want_saved_acc.wrapping_mul(31).wrapping_add(v));
        }
    }
    // Check the other slot's output at `del_c` (while both `[0, 1]` are live)
    let want_other = other_base + del_c * other_mul;
    let other_pat = if other_idx == 0 { "[f_other, ..]" } else { "[_, f_other, ..]" };

    let code = format!(
        "{{
  let c = i64:0;
  c <- select c < i64:{end} {{ true => c + i64:1, false => never() }};
  let ticks_before = i64:0;
  let ticks_after = i64:0;
  let ticks_live = i64:0;
  let ticks_late = i64:0;
  let ticks_other = i64:0;
  let rb = &mut ticks_before;
  let ra = &mut ticks_after;
  let rl = &mut ticks_live;
  let rlate = &mut ticks_late;
  let rother = &mut ticks_other;
  let saved: fn(x: i64, r: &mut i64) -> i64 = never();
  let before_out = saved(i64:5, rb);
  let xs: Array<i64> = [i64:0];
  xs <- select c {{
    i64:{grow_c} => [i64:0, i64:1],
    i64:{del_c} => {shrink_to},
    _ => never()
  }};
  let mk = |i: i64| {{
    let oi = once(i);
    let st = mod ds dynamic {{
      sig {{ use core; use str; use array; use super::c; val f: fn(x: i64, r: &mut i64) -> i64 }};
      source select oi {{
        k@ i64:0 => k ~ r#\"use str::len;
          type C = Abstract<i64>;
          let f = |x: i64, r: &mut i64| -> i64 {{
            *r <- c ~ (*r + i64:1);
            len(\"abc\") + C(x).0 * i64:{c0}
          }}\"#,
        k => k ~ r#\"use array::len;
          let f = |x: i64, r: &mut i64| -> i64 {{
            *r <- c ~ (*r + i64:1);
            len([i64:1, i64:2]) + x * i64:{c1}
          }}\"#
      }}
    }};
    ds::f
  }};
  let slots = array::map(xs, |i| mk(i));
  saved <- select c {{ i64:{save_c} => c ~ slots[i64:{save_idx}]$, _ => never() }};
  let after_out = saved(i64:5, ra);
  let live_saved = saved(c, rl);
  let saved_acc = i64:0;
  saved_acc <- live_saved ~ (saved_acc * i64:31 + live_saved);
  let other_fn = select slots {{ {other_pat} => f_other, _ => never() }};
  let other_cur = other_fn(c, rother);
  let other_val = i64:0;
  other_val <- select c {{ i64:{del_c} => c ~ other_cur, _ => never() }};
  let late_xs: Array<i64> = never();
  late_xs <- select c {{ i64:{late_c} => [i64:1], _ => never() }};
  let late_out = array::map(late_xs, |e| saved(e, rlate));
  let late_fires = i64:0;
  late_fires <- late_out ~ (late_fires + array::len(late_out));
  let ok = ticks_before == i64:{ticks_before}
    && ticks_after == i64:{ticks_after}
    && ticks_late == i64:0
    && late_fires == i64:0
    && saved_acc == i64:{want_saved_acc}
    && other_val == i64:{want_other};
  let snap = select c {{
    i64:{end} => c ~ (ok, ticks_before, ticks_after, ticks_late, late_fires, saved_acc, other_val),
    _ => never()
  }};
  select snap {{
    (true, _, _, _, _, _, _) => `Held,
    s => `{tag}(s)
  }}
}}",
        tag = crate::TWIN_TAG,
    );
    let sched = Schedule {
        max_cycles: (end as u64) + 64,
        max_events: 8192,
        ..Schedule::default()
    };
    sched.render(&code)
}

/// Twin family 3: nested dynamic modules (`outer` declaring `inner`).
/// Reloading `inner` retires `saved_inner` while `saved_outer` and `outer`
/// keep running; a failed outer reload keeps both running; a successful
/// outer reload retires `saved_outer` too.
pub(crate) fn gen_nested_reload_twin(rng: &mut Rng, fault: Fault) -> String {
    let k_in0 = 2 + rng.below(5) as i64;
    let k_in1 = 20 + rng.below(9) as i64;
    let k_out1 = 100 + rng.below(20) as i64;
    let inner_reload_c = 6i64;
    let outer_fail_c = 9i64;
    let outer_reload_c = 11i64;
    let end = 14i64;

    // Timeline:
    //   c = 2: outer load 0 compiles; inside it `inner` compiles load 0 (`g(x) = x + k_in0`).
    //   c = 3: `saved_out <- outer::ofn` and `saved_in <- outer::ifn` (both land at c = 4).
    //   c = inner_reload_c (6): `inner` reloads to load 1 (`g(x) = x + k_in1`):
    //       - `saved_in` retires immediately at c = 6!
    //       - `saved_out` stays LIVE!
    //       - `outer::call_in(c)` switches from `c + k_in0 + 1` to `c + k_in1 + 1`!
    //   c = outer_fail_c (9): `outer` fails reload -> rolls back, `saved_out` stays LIVE!
    //   c = outer_reload_c (11): `outer` reloads to load 1 (`ofn(x) = x + k_out1`):
    //       - `saved_out` retires immediately at c = 11!
    //       - `outer::call_in(c)` switches to `c + k_out1`!
    let mut want_sin_acc = 0i64;
    let mut pending_sin: Option<i64> = None;
    let mut want_sout_acc = 0i64;
    let mut pending_sout: Option<i64> = None;
    let mut want_call_acc = 0i64;
    let mut pending_call: Option<i64> = None;

    for t in 0..=end {
        if let Some(v) = pending_sin.take() {
            want_sin_acc = v;
        }
        if let Some(v) = pending_sout.take() {
            want_sout_acc = v;
        }
        if let Some(v) = pending_call.take() {
            want_call_acc = v;
        }
        // `saved_in` is live on c = 4..inner_reload_c (retires at inner_reload_c)
        if t >= 4 && (t < inner_reload_c || fault == Fault::MissedRetire) {
            let v = t + k_in0;
            pending_sin = Some(want_sin_acc.wrapping_mul(31).wrapping_add(v));
        }
        // `saved_out` is live on c = 4..outer_reload_c (survives inner_reload_c and outer_fail_c)
        let sout_alive = t >= 4
            && t < outer_reload_c
            && (fault != Fault::FailedReloadRetired || t < outer_fail_c);
        if sout_alive {
            let v = t * 3 + 7;
            pending_sout = Some(want_sout_acc.wrapping_mul(31).wrapping_add(v));
        }
        // `outer::call_in(c)` is live from c = 2 onward
        if t >= 2 {
            let v = if t >= outer_reload_c {
                t + k_out1
            } else if t >= inner_reload_c {
                t + k_in1 + 1
            } else {
                t + k_in0 + 1
            };
            pending_call = Some(want_call_acc.wrapping_mul(31).wrapping_add(v));
        }
    }

    let outer0 = format!(
        "let isrc: string = select c {{ \
           i64:2 => r\"let g = |x: i64| x + i64:{k_in0}\", \
           i64:{inner_reload_c} => r\"let g = |x: i64| x + i64:{k_in1}\", \
           _ => never() \
         }}; \
         let ir = mod inner dynamic {{ \
           sig {{ val g: fn(x: i64) -> i64 }}; \
           source isrc \
         }}; \
         let ofn = |x: i64| x * i64:3 + i64:7; \
         let ifn = inner::g; \
         let call_in = |x: i64| inner::g(x) + i64:1"
    );
    let outer1 = format!(
        "let ofn = |x: i64| x + i64:{k_out1}; \
         let ifn = |x: i64| x + i64:{k_out1}; \
         let call_in = |x: i64| x + i64:{k_out1}"
    );
    let outer_fail = "let ofn = |x: i64| nope_outer(x)";

    let code = format!(
        "{{
  let c = i64:0;
  c <- select c < i64:{end} {{ true => c + i64:1, false => never() }};
  let osrc: string = select c {{
    i64:2 => {o0},
    i64:{outer_fail_c} => {ofail},
    i64:{outer_reload_c} => {o1},
    _ => never()
  }};
  let ost = mod outer dynamic {{
    sig {{
      use core;
      use super::c;
      val ofn: fn(x: i64) -> i64;
      val ifn: fn(x: i64) -> i64;
      val call_in: fn(x: i64) -> i64
    }};
    source osrc
  }};
  let saved_out: fn(x: i64) -> i64 = never();
  let saved_in: fn(x: i64) -> i64 = never();
  saved_out <- select c {{ i64:3 => c ~ outer::ofn, _ => never() }};
  saved_in <- select c {{ i64:3 => c ~ outer::ifn, _ => never() }};
  let sin = saved_in(c);
  let sin_acc = i64:0;
  sin_acc <- sin ~ (sin_acc * i64:31 + sin);
  let sout = saved_out(c);
  let sout_acc = i64:0;
  sout_acc <- sout ~ (sout_acc * i64:31 + sout);
  let callv = outer::call_in(c);
  let call_acc = i64:0;
  call_acc <- callv ~ (call_acc * i64:31 + callv);
  let ok = sin_acc == i64:{want_sin_acc}
    && sout_acc == i64:{want_sout_acc}
    && call_acc == i64:{want_call_acc};
  let snap = select c {{
    i64:{end} => c ~ (ok, sin_acc, sout_acc, call_acc),
    _ => never()
  }};
  select snap {{
    (true, _, _, _) => `Held,
    s => `{tag}(s)
  }}
}}",
        o0 = raw_string(&outer0),
        o1 = raw_string(&outer1),
        ofail = raw_string(outer_fail),
        tag = crate::TWIN_TAG,
    );
    let sched = Schedule {
        max_cycles: (end as u64) + 64,
        max_events: 8192,
        ..Schedule::default()
    };
    sched.render(&code)
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::{Pair, check};
    use std::time::Duration;

    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn dyn_twins_hold_and_catch_injected_faults() {
        let timeout = Duration::from_secs(30);
        for seed in 1..=6u64 {
            let mut rng = Rng::new(seed);
            for prog in [
                gen_reload_retire_twin(&mut rng, Fault::None),
                gen_slot_delete_twin(&mut rng, Fault::None),
                gen_nested_reload_twin(&mut rng, Fault::None),
            ] {
                let d = check(&prog, timeout).await;
                assert!(d.is_none(), "seed {seed} diverged: {d:?}\n{prog}");
            }
        }
        // Verify each fault trips `Pair::Twin`
        for (fault, make) in [
            (
                Fault::MissedRetire,
                gen_reload_retire_twin as fn(&mut Rng, Fault) -> String,
            ),
            (Fault::FailedReloadRetired, gen_reload_retire_twin),
            (Fault::StaleSigImpl, gen_reload_retire_twin),
            (Fault::SlotDeleteMissedRetire, gen_slot_delete_twin),
            (Fault::MissedRetire, gen_nested_reload_twin),
        ] {
            let mut rng = Rng::new(42);
            let prog = make(&mut rng, fault);
            let d = check(&prog, timeout).await;
            assert!(
                matches!(&d, Some(d) if d.pair == Pair::Twin),
                "fault {fault:?} was not caught: {d:?}\n{prog}"
            );
        }
    }
}
