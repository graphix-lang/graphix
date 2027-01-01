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
  `audio::effect` structs (and the `&f64` level in `#sends`) are subscribed
  directly and tune live over `#fade` with zero struct or array reallocation.
  Plain fields (`effect::delay.#time`, `effect::delay.#effects`) and bus chains
  (`#effects`, `#sends`) are structural; changing them structurally after bus
  creation returns `` `AudioError `` while keeping the running bus intact.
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

## Procedural PCM and offline rendering

```graphix
{{#include ../examples/stdlib/audio_synth.gx}}
```
