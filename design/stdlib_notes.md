# Stdlib notes

Status: current principle.
Pins: each package's tests; `book/src/stdlib/`.

Notes on single packages that span more than one file.

- Conventions. The subject of an operation is its first positional
  argument. A required argument takes a label where its role differs
  from a neighbor's and its type does not (two strings, two integers,
  two values of any type), so that the check could not catch the two
  swapped: the label documents the call for its reader and its writer.
  The parser wants labels before positionals, so a labeled operand puts
  the subject last (`str`, `re`, `write_all`, the reactive combinators).
  `?#` is an option with a default. `trigger` (positional, last) or
  `?#trigger` says when to run again; `#clock` paces a combinator. An
  error tag ends in `Error` and carries text; `str`'s functions share
  `StrError`. An io failure carries its kind before its text
  (`sys::io::IOError`, built by `io_error`, `io_failed` and `ioerr!` in
  the sys package: `IoKind::of` maps the operating system's kind), so a
  program tests the kind and never the words. A timer's timeout is a
  `duration`, which is never invalid, so `after_idle` cannot fail and
  `timer` fails only on a bad repeat. A common operator logs and bottoms on a bad argument, a
  rare function answers a catchable error.

- Collections (Eric, D66). `Collection`'s methods are the one vocabulary
  of Array, List and Map: beside the traversals it has `is_empty`,
  `contains`, `all`, `exists`, `count`, `sum`, `product`, `min`, `max` and
  `to_array`, each a default written as a fold, which fused runs at a
  hand-written loop's speed; an impl overrides with a builtin only where
  one measured faster (`find`, `map`, `filter`, `len`, `to_array`: a
  default that builds a tagged value an element is 5 to 16 times slower
  than its intrinsic). Each package exports the same names for its own
  type (`array::contains`, `list::sum`), and `array` and `list` add
  `position`. A Map is a collection of its values in `map::` as in the
  trait: `map`, `filter`, `filter_map`, `fold`, `find`, `find_map` and
  `flat_map` give their callback a value and keep the keys, and each has
  a `_kv` form whose callback takes the key and the value, two arguments
  (the trait cannot give the key: its one hole is the value's type; what
  a callback answers where a map is rebuilt is still a pair, and so is
  the entry a `find_kv` answers). Every one of them but the folds is a
  loop whose slots may fork, a map's as an array's and a list's, and a
  find asks its callback of every element; `keys`, `values` and
  `contains_key` beside them. Core registers the builtins its impls and
  defaults need and the packages bind the names (`core_list_cons`,
  `core_list_to_array`, `core_list_to_array_rev`, `core_map_values`, as
  the three `len`s). Bench: `bench/collection/`, `~/ptmp/bench-nov30/`.
  A builtin that walks a collection takes any of the runtime's three. A
  plain parameter is typed `CoreCollection<T>` (`buffer::encode` and
  `decode`'s specs, `db::get_many`'s keys and `batch`'s ops, sqlite's
  `params`, the json and pack `write_many`) and its Rust reads it through
  `graphix_package_core::elements` (borrowed, in order: an array's
  elements, a list's heads, a map's values) or `elements_array`. A
  variadic over "one or a collection of them" spells the union, since a
  trait cannot stand inside one (`@args: [string, Array<string>,
  List<string>, Map<'k, string>]`: `str::join` and `concat`,
  `sys::join_path`, `mean`, `buffer::concat`, the watch functions), and
  reads through `spread`. What stays an array: a struct's field (every
  widget's `items`, `rows` and `children`, http headers, a process's
  `args`), since a field cannot be typed by a trait and a widget indexes
  by position; a defaulted label; what needs an index (`rand::pick`,
  `shuffle`); and what is named for it (`from_array`).

- `xls`: calamine opens every BIFF xls sheet densely, including for
  `sheets`; `MAX_CELLS` is a post-open limit for xls, not an opening
  memory bound. The ods preflight does not cover xls. This accepted
  limitation is documented in `book/src/stdlib/xls.md` and `UPSTREAM.md`.

- `sys::process`: a child lives in a task of its own (`own_child`),
  which selects on its exit against kill requests over `ctl` and reaps
  it; dropping the last `Proc` closes `ctl`, which kills a
  `kill_on_drop` child; redirects are `Pipe`/`Inherit`/`Null`. Shell tests are Unix-gated; the stdout and
  wait-status ones have `cmd.exe` twins.

- `sys::io` streams: a stream is one handle
  (`Halves`: the two halves locked apart, the read buffer, close) over a
  boxed tokio IO object of whatever type its maker gives (`StreamKind`),
  and every stream type registers `dyn StreamHandle` with netidx-value's
  trait registry, so a builtin of any package finds the handle of a stream
  of any other (`stream_of`). An operation on the whole object asks for
  the type it needs. `BufRead` is such a stream: a Graphix type does not
  implement it (the check refuses the impl, `design/traits.md` section 8). A reader written in Graphix goes through
  `sys::io::buffered`, a stream whose reads ask the graph for bytes
  (`fed.rs`: a read that finds nothing says how many it wants, the call
  that made the stream reads its reader and feeds what comes).
- The end of a stream is `` `Eof `` in its reader's own value, never
  empty bytes and never a separate event, so it is ordered behind the
  data: `read`, `read_exact` and `fill` answer `[bytes, `Eof]`
  (`read_bytes`: no bytes is the end unless none were asked for), a line
  reader pushes it after its last line, `read_many` answers it after its
  last batch. A typed read of one value answers it as its error, since
  its value can be of any type, a variant `` `Eof `` included. A stream
  the graph feeds ends at its reader's `` `Eof `` (`fed::Chunk::End`); a
  chunk of no bytes asks again. Pins:
  `lib_tests::sys::readers_answer_the_end_of_their_stream`,
  `lib_tests::tcp::tcp_serve_ends_when_its_client_leaves`,
  `lang::traits::graphix_defined_read*`.
- `sys::io` readers: a reading stream reads through one buffer of its
  own (`BufferedRead`), so `BufRead::fill`/`consume` and every other read
  of it take bytes in one order. A fill reads up to the size it is asked
  (`MAX_FILL` at most, and a file read is given as much at once) and
  answers a view shared with the stream (`BufferedRead::shown`), so a
  large buffer costs no copy a call; a reader that edits the buffer in
  place (the line reader, an unread) moves it back first (`settle`). The
  typed readers of a stream are Rust (`typed.rs`, generic over core's
  `ReadFormat` and `FrontFormat`, which `json` and `pack` give): a task
  takes the read half, reads `#buf_size` bytes where the stream holds
  none, and posts the bytes it holds; the node parses the values at their
  front and casts them, on the runtime's thread where they are used (a
  value parsed on the task is freed across threads: 2.3 s against 1.1 s
  a million records), and tells the task how many bytes to take, or to
  read more where they hold no whole value. The task keeps the read half
  until then, so nothing reads between the parse and the take. A batch is
  what the stream holds, up to its size. The cast stops before a value
  it refuses, which the next request answers and takes alone; a parse
  error takes nothing. `read` answers text in the cycle it arrives and
  queues its stream reads; `read_many` is a run: the stream starts it,
  `` `Next `` and a free clock ask batches, an empty batch is `` `Eof ``
  and ends it, as an error, a `` `Stop `` and a sleep do. A value larger
  than a read is parsed again from its start at each read, the cost
  `#buf_size` is there to avoid. One value takes at most `#limit` bytes
  (`Site::found`): a whole one over it is refused and taken as a value
  the cast refuses is, and one the stream holds more than the limit of
  with no end in sight is refused with nothing taken, so a reader's
  memory is the limit and one read. Pins: `lib_tests::json`
  (`json_read_many_*`, `json_reads_a_stream_one_value_a_call`,
  `stream_reads_carry_a_value_across_its_buffers`, `pack_reads_a_stream`),
  `lib_tests::sys` (`a_stream_of_ones_own_reads_under_a_buffer`).

- Servers on a tcp socket: `http::serve` and `sys::tcp::serve` are one
  node (`sys::serve::Serve<R, S>`): the socket kept across restarts, the
  accept loop under `max_connections`, the inbox a connection posts its
  requests to and core's `Handler`, which gives each request an instance
  of the handler. A `Service` says what a connection does: http runs
  hyper over it and posts each request with where its response goes; tcp
  posts the connection itself, as a stream, and holds it (and its
  `max_connections` permit) until the program closes the stream, the
  handler's instance is gone (a raise, the server's stop: the asker's
  drop), or the server closes its connections, and then closes it. The
  stream is the program's: a handler's values are no answer, so its
  instance is held past them (`Reply::reply_held`) and released when the
  connection ends. There is no `listen` or `accept`: a set of
  connections is not a collection a program keeps. Pins: `lib_tests::tcp::tcp_serve_*`,
  `lib_tests::http`.

- `http` bodies: a body that arrives is a stream type of http's own
  (`http::Body`, made by sys's `stream_type!`, so every stream reader
  finds its handle) over the chunks hyper or reqwest delivers (`Chunks`);
  a request is handed to its handler when its head is read, and a
  response answers with its head. A body that goes out is whole bytes or
  a stream handle (`Outgoing`), read in chunks (`chunks`): the Graphix
  wrappers of `request` and `serve` pass a `'r: Read` through
  `sys::io::buffered`, which is the reader itself where it is a runtime
  stream and a stream the call feeds where it is written in Graphix, so
  the builtins never see a Graphix reader. A reply whose body is a stream
  holds its handler's instance, which may be feeding it
  (`Reply::reply_held`, core's `Handler`), until the body has been sent
  or its connection is gone (`Sent`). Pins: `lib_tests::http`
  (`http_a_reply_streams_*`, `http_a_request_streams_its_body`,
  `http_json_reads_a_body`, `http_a_stream_past_max_body_is_a_read_error`).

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
