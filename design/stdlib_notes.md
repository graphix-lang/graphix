# Stdlib notes

Status: current principle.
Pins: each package's tests; `book/src/stdlib/`.

Notes on single packages that span more than one file.

- `xls`: calamine opens every BIFF xls sheet densely, including for
  `sheets`; `MAX_CELLS` is a post-open limit for xls, not an opening
  memory bound. The ods preflight does not cover xls. This accepted
  limitation is documented in `book/src/stdlib/xls.md` and `UPSTREAM.md`.

- `sys::process`: a child lives in a task of its own (`own_child`),
  which selects on its exit against kill requests over `ctl` and reaps
  it; dropping the last `Proc` closes `ctl`, which kills a
  `kill_on_drop` child; redirects are `Pipe`/`Inherit`/`Null`. Shell tests are Unix-gated; the stdout and
  wait-status ones have `cmd.exe` twins.

- `sys::io` readers: a reading stream reads through one buffer of its
  own (`BufferedRead`), so `BufRead::fill`/`consume` and every other read
  of it take bytes in one order. A fill reads up to the size it is asked
  (`MAX_FILL` at most, and a file read is given as much at once) and
  answers a view shared with the stream (`BufferedRead::shown`), so a
  large buffer costs no copy a call; a reader that edits the buffer in
  place (the line reader, an unread) moves it back first (`settle`). The
  readers ask for `sys::io::default_buf_size`, 4 MiB, or their
  `#buf_size`: a value larger than a read is parsed again from its start
  at each read, the cost the size is there to avoid. `sys::io::buffered` gives a
  `Read` written in Graphix the same, an empty cursor whose buffer the
  wrapper feeds (`sys_io_feed`). A format reads a stream through a
  synchronous builtin that takes whole values off the front of a buffer
  (core's `FrontFormat`/`TypedFront`: JSON by serde's stream
  deserializer, where a number or literal at the buffer's end waits; pack
  by its decoder, where a length past the data waits). The loops are
  Graphix (`io.gx`): `frames` is fill, parse, consume, one batch a call,
  the calls of a site queued; `batches` is a run of them, its requests
  counted in variables so one that arrives during a read is kept. Each
  async step there is asked by one event, in a `fresh` arm or outside
  any arm: a select gives its arm's last value again when its scrutinee
  fires, and a call fires for each argument that does. A batch is what
  the stream holds, up to its size: the loop waits while it has no whole
  value, never for more. The format builtin casts value by value and
  stops before one refused, which the next call answers and consumes
  alone; a parse error leaves the stream where it was. `json::read` and
  `pack::read` call the loop through a function delivered with the first
  stream, so a site that reads only text builds none of it (a collection
  callback is an instance an element). Pins: `lib_tests::json`
  (`json_read_many_*`, `json_reads_a_stream_one_value_a_call`,
  `pack_reads_a_stream`), `lib_tests::sys` (`batches_read_what_a_parser_finds`,
  `a_stream_of_ones_own_reads_under_a_buffer`).

- `tui`: a display holds no descriptor: what is written to stdout or
  stderr while it runs goes where the stream points, over the display on
  a terminal. It reads the terminal's events on a thread of its own whose
  every crossterm poll is bounded, and gives the terminal back once that
  thread has stopped, or after a bounded wait for a terminal that went
  away (`Events`); never crossterm's `EventStream`
  (UPSTREAM.md), whose feature the workspace leaves off.

- GUI (iced): uses the iced sub-crates directly; `GuiTestHarness::dt()`
  downcasts; updates walk every window’s widget tree, including newly
  compiled children (`design/gui_updates.md`); tests fire callbacks via `gx.call(callable_id, args)`;
  test contexts default to `NetConfig::Internal`; publisher coalescing
  collapses rapid updates — space them with timers. A control's send
  (`widgets::Echoes`) shows until echoed, and is rejected only when its
  call was answered and it is not echoed once the runtime is idle: a
  widget left waiting asks `GXHandle::notify_idle`, and the
  `GXEvent::Idle` that answers comes after every update before it, to
  the display's `CustomDisplay::idle`.

- Package manager: `packages.toml` v2 (`[stdlib]` tracks the shell
  version, `[packages]` for externals); `update` presents a maskable
  change set and builds before writing the manifest; hard error on
  non-TTY without `--yes`. Rebuilds refuse an executable beneath Cargo
  build markers (`.rustc_info.json` or a profile's `.cargo-lock`), before
  unpacking and again before replacement; binaries installed elsewhere
  may rebuild.
