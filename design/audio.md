# Audio (`graphix-package-audio`)

Status: built 2027-01-01
Pins: `stdlib/graphix-package-audio/src/test.rs`, `stdlib/graphix-tests/src/lib_tests/audio.rs`, `graphix-compiler/src/fusion/standalone.rs`

`graphix-package-audio` wraps Kira (`0.12.6`) behind reactive mixer buses,
live-tunable effects, sample-accurate clocks, static and streaming playback,
an offline mock renderer, and JIT-compiled custom DSP callbacks.

## Thread ownership

Three threads participate in a running audio graph:

1. **Graphix runtime thread** (`Apply::update`, `sleep`, `reborn`, `delete`):
   - Owns every builtin node (`Open`, `TrackNode`, `SendNode`, `ClockNode`,
     `ClockTimeNode`, `ClockTicksNode`, `Play`, `Player`, `MockRender`,
     `CustomEffectNode`), every `RefWatch`, and every `EffectChain`/`SendChain`.
   - Calls Kira control-plane handles (`MainTrackHandle`, `TrackHandle`,
     `SendTrackHandle`, `ClockHandle`, `StaticSoundHandle`,
     `StreamingSoundHandle`, `Effect` handles). Control handles push
     lock-free commands to Kira's audio thread.
   - Calls `output.play(data)` for both static and streaming sounds. A
     streaming open decodes on a blocking pool thread and hands the unopened
     `StreamingSoundData` back via `StreamOpenOutcome`, so a stream cancelled
     by source replacement, sleep, delete, or rebirth never starts playing.
   - Drops retired `#param` values handed back from custom effects and logs
     custom-effect runtime faults.

2. **Blocking worker threads** (`tokio::task::spawn_blocking` / `Reaped`):
   - Open the hardware device (`AudioManager::<CpalBackend>::new`), load/decode
     audio files (`audio::load`, `audio::decode`), and open/decode streaming
     sources (`StreamingSoundData::from_file` / `from_cursor`).
   - Drop `Manager::Cpal` through `graphix_package_core::Reaped` so closing a
     cpal audio stream never stalls the Graphix runtime thread.

3. **Kira audio thread** (or the caller's thread inside `audio::mock_render`):
   - Processes mixer buses, built-in effects, clocks, and `KiraCustomEffect`.
   - Never acquires blocking locks on Graphix state, never drops arbitrary
     `Value`s (old custom `#param`s are swapped into `CustomShared`'s
     `retired` slot for the runtime thread to drop), and never calls
     `log::error!` (bottoms and fatal faults set atomic flags polled by the
     runtime thread).

## Buses, effect chains, and `RefWatch`

- **Engine topology.** `EngineInner` keeps `#volume` and `#effects` on Kira's
  `MainTrack` (covering both dry sub-tracks and send returns) and exposes an
  internal unity `master` sub-track that implements `Engine.#paused`.
- **Tunable vs structural split.** Parameters typed as `&T` (effect fields,
  custom `#param`, and `#sends` volumes) are watched directly through
  `RefWatch` (`ref_watch.rs`), which resolves place references `(root, path)`
  via `ExecCtx::ref_target`, subscribes to `root` (and `cell` for dynamic
  place paths), and updates Kira handles without reallocating effect structs
  or rebuilding buses. Structural fields (`delay.#time`, `delay.#effects`,
  `custom`'s `#state`/`process`, effect list shapes, send targets) are fixed
  when the bus is created; structural changes after creation return
  `` `AudioError `` while keeping the running bus intact.
- **`Unset` -> `Pending` -> `InFlight` -> `Live` chains (`effects.rs`).**
  - `EffectChain` starts `Unset`. Before bus creation, `reset_to_pending`
    binds `RefWatch`es into `Pending`. Creation waits until `poll_pending`
    reports every watched ref has a value, then `build_in_flight` / `build_into`
    builds Kira effects into the track/main/send/delay builder (`EffectSink`)
    and transitions to `InFlight` or `Live` (restoring `Pending` on failure
    without leaking subscriptions).
  - For async `Open` (`Backend::Default`), `build_in_flight` keeps the built
    `Vec<LiveEffect>` inside `ChainState::InFlight` so `refs`, `release`, and
    `demote_to_pending` always cover in-flight effects without a side field.
    Re-triggering or sleeping while `open_cpal` is running or waiting in
    `pending_outcome` releases the in-flight chain, and the next attempt binds
    `#effects` again; when `OpenOutcome` succeeds, `attach_in_flight`
    transitions `InFlight` to `Live` and `apply_live_bus` applies any
    `#effects` or level updates that arrived while in flight. If an
    `OpenOutcome` or `StreamOpenOutcome` lands in a cycle where an argument is
    bottom, the outcome is stored until arguments return.
  - Creation retry across `Open`, `TrackNode`, `SendNode`, `ClockNode`, and
    `Player` is unified behind `CreateGate<T>` (`types.rs`) with states
    `Idle`, `Pending`, `Failed`, and `Retrying`: a request retries only when
    not yet failed, the output is bottom, or an input changed; `sleep` drops
    unattempted `Pending` requests while keeping `Failed` requests and
    returning an interrupted `Retrying` async recovery back to `Failed` so
    wake recovers instead of stranding the old error. Triggering a live `Open`
    binds the new request's effects in a chain of their own
    (`pending_effects`), so the running engine keeps its `Live` chain and
    follows its levels until `launch_open` swaps the new one in. A sleep that
    drops the request drops that chain alone. While a request waits for an
    effect or send level and nothing is live (a first creation, a bus that
    changed parent, an open cancelled by another trigger), the output is
    bottom (`CreateGate::waiting`), since nothing controls the handle it last
    held; a failed request keeps its error, and gives it again after a bottom.
    A `Player` whose untried source is dropped by a sleep forgets the error of
    the source before; it has a `Stopped` to keep only if its last sound ended
    or its source is null, since a sound stopped for a source that then failed
    or was superseded leaves no status (`stop_voice` clears `has_emitted`).
  - Standing errors are stored in `last_err: Option<Value>` on each bus,
    clock, and player node, so if another argument goes bottom and returns
    while the error still stands, the error is restored with
    `all_tag.firing()` instead of leaving the output bottom. When a newer
    invalid level is mended while an earlier one is still invalid, `StandingErr`
    surfaces the remaining error without oscillating on unrelated ticks.
  - `Open`, `TrackNode`, and `Player` track the last pause state sent to Kira
    (`bus_paused` / `voice_paused`) so repeated `#paused: false` fires (or
    `#paused` returning `false` from bottom) do not re-issue `resume_at` with
    a delayed `#when`/`#fade`. `Player` records `poll_due` when a poll timer
    fires while another argument is bottom so the poll runs and re-arms once
    arguments return without waking the program during bottom cycles.
  - When a `TrackNode` or `SendNode` switches to a new parent/engine (even
    while `#effects` is bottom), `demote_to_pending` transitions the chain
    back to `Pending` before inspecting arguments so the rebuilt bus always
    gets its effects.
  - On `Live` updates, `rebind` and `poll` walk every parameter and effect
    without early return, applying all valid updates, tracking per-parameter
    validity (`ParamWatch::bad` / `ParamWatch::dirty` / `struct_bad`), and
    reporting the first error. Each level control is stored in `Level<T>` with
    a `DirtyState` (`Clean` / `Fresh` / `Waiting`) cleared only once Kira
    accepts the update (or the value itself fails validation); a valid level or
    watched `&` parameter blocked on an invalid `#fade`/`#when` reports that
    error once on `Fresh -> Waiting` and then waits silently until `#fade` or
    `#when` becomes valid, so unrelated wakes never refire the error. Buses
    with live custom effects poll `CustomEffectHandle::poll_maintenance` via
    `CustomPoll` (on `Mock` via `mock_listeners`, on `Cpal` via a 1 s timer),
    and faulted custom effects count as invalid so recovery never restores a
    silenced bus.
- **Dense delivery, organic firing, and wake sync.**
  - All audio nodes read arguments with `read_arg` (preserving bottomness,
    `FIRED`, and `MOVED`). Any bottom argument makes the call bottom
    (`set_bottom_as`) while preserving the live bus/voice so its handle or
    status returns when the argument does.
  - Level controls (`#volume`, `#rate`, `#pan`, `#paused`, `#loop`, `#fade`,
    `#when`, `#effects`, `#sends`, `#speed`, `#state`, `#progress`) apply on
    `tag.is_fired() || tag.moved()`, so changes made while an arm slept take
    effect on wake. Event inputs (`#seek`, `play.sound`, `player.source`,
    `open.trigger`, `clock_time.trigger`) keep `is_fired()`; `#seek` on a live
    `Player` is banked in `pending_seek` across bottom-argument cycles and
    dropped when a new source starts or the node sleeps.
  - `#fade` is validated at creation and when changed, and resolved lazily
    only when a command actually needs a `Tween`.
- **Kira pause/resume workaround (`UPSTREAM.md`).** Kira 0.12.6 reads its
  `pause` command slot before its `resume` slot, so unpause followed by pause
  within one audio block leaves playback running. `PauseGuard` (`types.rs`)
  tracks paused handles (`Master`, `Track`, `Voice`) and re-sends `pause`
  whenever Kira reports `Playing`, `Resuming`, or `WaitingToResume` (on
  `Mock`, after each 128-frame chunk inside `mock_render`; on `Cpal`, via a
  short cancellable background poll cancelled before any `resume_at`, stop,
  or drop).
- **Sleep and wake.** Summarized in `design/async_sleep_outputs.md`.

## Offline mock renderer

`Backend::Mock(sample_rate)` builds an `AudioManager<OfflineBackend>` that
renders frames deterministically on demand in 128-frame chunks via
`audio::mock_render`, reconciling `PauseGuard` watches after each chunk's
`on_start_processing()` pass and notifying registered `mock_listeners`
(`Player`, `ClockTicksNode`) once rendering finishes so playback state
transitions and clock ticks propagate without wall-clock timers.

## Off-thread custom DSP (`StandaloneKernel`)

`audio::effect::custom` compiles a pure Graphix callback into a
`StandaloneKernel` (`graphix-compiler/src/fusion/standalone.rs`) that runs
directly on Kira's audio thread with no `ExecCtx`:

- **Compile-time gates.**
  - At `--check` time, `effect.gxi` bounds `'s: Concrete + NoFun, 'p: Concrete + NoFun`,
    rejecting undecided types, functions, and references in `#state` and `#param`.
  - At build time (`--expand` / startup), `effect::custom` wraps a dead
    `select false { #[native] true => process(ps, pp, pl, pr, pdt), false => null }`
    probe passed to `CustomEffectNode::fuse_args` -> `verify_fused_probe`.
    `#[native]` enforces full fusion; `verify_fused_probe` rejects I/O
    (`facts.io`), catch raises (`facts.raises`), abstract Eq/Ord/Display
    hooks (`meets_abstract`), and any varying capture (`CompileCtx::var_varies`,
    directing callers to `#param`). All probe refusals carry
    `BuildOnlyRefusal`.
- **Off-thread execution.** `StandaloneKernel::compile` fuses the callback
  into a self-contained kernel, repeats the purity and `var_varies` checks,
  snapshots constant captures once, and pins its code
  and records so `Jit::relocate` never unmaps code running on the audio
  thread (`design/jit_memory.md`). `with_batch` installs the kernel's cloned
  `Env` and disables parallel loop forking for the audio block.
- **Stated JIT exception (`design/strict_fusion.md`).** Because the node-walk
  requires an `ExecCtx` on the runtime thread, `audio::effect::custom`
  requires the JIT and returns `` `AudioError `` under `--no-fusion` or when
  JIT is unavailable. The differential fuzzer excludes `effect::custom` from
  engine comparisons.
