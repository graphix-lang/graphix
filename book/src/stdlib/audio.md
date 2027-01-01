# audio

The `audio` module provides real-time audio playback, mixer buses, file and
byte decoding (WAV, OGG, MP3, FLAC), procedural PCM buffers, and an offline
mock renderer for headless tests.

```graphix
{{#include ../../../stdlib/graphix-package-audio/src/graphix/mod.gxi}}
```

## Reactive buses and playback

- `audio::open` opens an output device (or `` `Mock(sample_rate) `` for
  offline rendering). Later changes to `#volume` and `#paused` update the
  master bus smoothly without reopening the device or re-emitting the `Engine`
  handle.
- `audio::track` creates a mixer bus under an `Engine` or parent `Track`
  (for example separate Music and SFX buses whose volumes bind directly to UI
  sliders).
- `audio::play` triggers overlapping one-shot sound effects each time its
  `sound` argument fires; `#volume`, `#rate`, `#pan`, `#start`, and `#fade_in`
  are read as standing levels so live game values such as `#pan: ship_x` do
  not trigger extra shots.
- `audio::player` drives continuous, looping, or streaming playback
  (`Sound`, `` `File(path) ``, or `` `Bytes(data) ``; `null` fades out and
  stops). Updating `#volume`, `#rate`, `#pan`, `#paused`, or `#loop` mutates
  the live voice smoothly without restarting it, and `#seek` jumps whenever a
  non-null duration fires.

## Procedural PCM and offline rendering

```graphix
{{#include ../examples/stdlib/audio_synth.gx}}
```
