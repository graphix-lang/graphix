# audio

The `audio` module provides real-time audio playback, mixer and send buses,
live-tunable effects, sample-accurate clocks and tweens, file and byte decoding
(WAV, OGG, MP3, FLAC), procedural PCM buffers, and an offline mock renderer for
headless tests.

All gain and volume levels are in **decibels (`f64`)**, where `0.0` is unity
gain and `audio::silence` (`-60.0`) is silence.

```graphix
{{#include ../../../stdlib/graphix-package-audio/src/graphix/mod.gxi}}
```

## Effects (`audio::effect`)

```graphix
{{#include ../../../stdlib/graphix-package-audio/src/graphix/effect.gxi}}
```

## Reactive buses, effects, sends, and clocks

- `audio::open` opens an output device (or `` `Mock(sample_rate) `` for
  offline rendering). `#volume` and `#effects` run on the engine's main track
  (covering both dry sub-tracks and send returns), and `#paused` pauses the
  engine's root bus smoothly over `#fade` without reopening the device or
  re-emitting the `Engine` handle.
- `audio::track` creates a mixer bus under an `Engine` or parent `Track` with
  optional `#effects` and post-fader `#sends` (`Array<(Send, &f64)>`).
- `audio::send` creates a shared effect return bus (such as a shared reverb or
  delay) owned by an `Engine` that any number of tracks can route into at
  independent live-tunable dB send levels.
- **Tunable vs structural effect parameters**: fields typed as `&T` inside
  `audio::effect` structs (including `effect::custom.#param`) and the `&f64`
  level in `#sends` are subscribed directly and tune live with zero struct or
  array reallocation. Plain fields (`effect::delay.#time`,
  `effect::delay.#effects`, and `effect::custom`'s `#state`/`process`) and bus
  chains (`#effects`, `#sends`) are structural; changing them structurally
  after bus creation returns `` `AudioError `` while keeping the running bus
  intact.
- `audio::clock` creates a sample-accurate musical clock (`Bpm`, `Hz`, or
  `Period`) controlled by `#state` (`` `Stopped ``, `` `Running ``, `` `Paused ``).
  Pass `StartTime` values (`` `Delayed ``, `` `At ``, `` `After ``, `` `NextBeat ``)
  to `#when` on `audio::play` and `audio::player` (governing both launch and
  unpausing) or inside `audio::tween(...)` for clock-scheduled fades and easing
  curves. `audio::clock_time` samples a clock on demand and `audio::clock_ticks`
  emits each whole-tick advance.
- `audio::play` triggers overlapping one-shot sound effects each time its
  `sound` argument fires; standing parameters (`#volume`, `#rate`, `#pan`,
  `#start`, `#fade_in`, `#when`) never trigger extra shots when they move.
- `audio::player` drives continuous, looping, or streaming playback
  (`Sound`, `` `File(path) ``, or `` `Bytes(data) ``; `null` fades out and
  stops). Updating `#volume`, `#rate`, `#pan`, `#paused`, or `#loop` mutates
  the live voice smoothly over `#fade` without restarting it, and `#seek` jumps
  whenever a non-null duration fires.

## Custom DSP effects (`audio::effect::custom`)

`audio::effect::custom` compiles a pure Graphix callback to native machine code
via JIT fusion and runs it directly on Kira's audio thread for every stereo
sample frame, on an `Engine`, `Track`, `Send`, or inside `effect::delay.#effects`.
Pass per-sample DSP state through `#state` and live-tunable controls through
`#param: &...` (latched lock-free at the start of each audio block). `process`
is checked at build time as if inside `#[native]` — non-fusable callbacks,
dynamic callees, I/O, catch raises, and varying captures are refused at build
time (`--expand` / startup); only constants, functions, and bindings computed
only from those may be captured (pass varying or tunable values through
`#param`). Undecided or function-typed `#state`/`#param` values are refused at
`--check` time. Under `--no-fusion`, attaching the bus returns `` `AudioError ``.

```graphix
let eng = audio::open(#backend: `Mock(u32:44100), null)$;
let mut cutoff = 800.0;
let lowpass = audio::effect::custom(
    #state: (0.0, 0.0),
    #param: &cutoff,
    |(yl, yr), fc, l, r, dt| {
        let a = 1.0 - math::exp(-2.0 * math::pi * fc * dt);
        let nl = yl + a * (l - yl);
        let nr = yr + a * (r - yr);
        ((nl, nr), nl, nr)
    }
);
let bus = audio::track(#effects: [lowpass], eng)$;
let _ = bus
```

## Procedural PCM and offline rendering

```graphix
{{#include ../examples/stdlib/audio_synth.gx}}
```
