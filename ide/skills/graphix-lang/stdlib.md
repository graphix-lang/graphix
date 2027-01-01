# The standard library

Core and `opt` are in `SKILL.md`. Each package's `.gxi` is the full signature list.

Argument conventions, so a call is right the first time. The subject (the
value operated on) is positional and FIRST: `array::map(a, f)`,
`list::take(l, n)`, `map::get(m, k)`, `sys::fs::open(path, mode)`. A
required argument is a LABEL where its role differs from a neighbor's and
its type does not, so the check could not catch them swapped; labels come
before positionals, so there the subject is LAST: `str::split(#pat: ",",
s)`, `str::replace(#pat: a, #rep: b, s)`, `re::is_match(#pat: p, s)`,
`sys::fs::write_all(#path: p, text)`, `hold(#clock: c, v)`, `take(#n: 3,
e)`. `?#` labels are options with defaults. An argument that only says
when to run again is `trigger`, positional and last (`sys::time::now(t)`),
or the option `#trigger` (`sys::net::list(#trigger: t, path)`); one that
paces a combinator is `#clock` (`hold`, `queue`, `queuefn`, `iterq`,
`rand`). A call that misses or misnames an argument is refused with the
function's signature. Error tags end in `Error`.

Every collection (`Array`, `List`, `Map` over its values, one a program
implements `Collection` for) has `fold`, `map`, `filter`, `filter_map`,
`flat_map`, `find`, `find_map`, `len`, `is_empty`, `contains(c, x)`,
`all(c, f)`, `exists(c, f)`, `count(c, f)`, `sum`, `product`, `min`
and `max`, which answer null for none, and `to_array`. Each package has
the same names for its own type (`array::contains(a, x)`,
`list::sum(l)`), and `array` and `list` have `position(a, f)`, the index
of the first element `f` accepts. A map is a collection of its VALUES:
`map::map(m, |v| ..)`, `map::fold(m, init, |acc, v| ..)`, `map::filter`,
`map::find` and the rest give the callback a value and keep the keys;
the `_kv` form gives it the key and the value, two arguments:
`map::fold_kv(m, init, |acc, k, v| ..)`, `map::filter_kv(m, |k, v| ..)`,
`map::find_kv`, and `map::map_kv(m, |k, v| (k, v))`, whose callback
answers the pair the new map holds. `map::keys`,
`map::values`, `map::contains_key(m, k)`; `map::contains(m, x)` asks
after a value; `cast<Array<('k, 'v)>>(m)` is the pairs, and
`cast<Map<'k, 'v>>(pairs)` the map of them. Call the trait's methods qualified, `use Collection as C;
C::sum(xs)`: `use Collection::*` takes core's own
`filter`, `count`, `all`, `min` and `max` away for the
rest of the block (`core::count(e)` still reaches them). `math::abs`, `signum`,
`min`, `max`, `clamp` and `pow` take any one numeric type (`math::pow(2,
10)`); the rest of `math` is `f64`. `str::is_empty`, `repeat(s, n)`,
`pad_start(?#fill, s, width)`, `pad_end`, and `find(#pat, s)`, which
answers a character index as `sub` takes; `re::replace(#pat, #rep, s)`;
`sys::env(name)` and `sys::cwd()`, null for none; `sys::fs::copy(#to,
path)`, `rename(#to, path)`, `append(#path, data)`;
`sys::time::format(t, fmt)` and `parse(#fmt, s)` (strftime, UTC),
`parts(t)` (a struct of `year` .. `nanosecond` and `weekday`) and
`unix(t)`. Generic numeric
code has no literal of its element's type: `math::zero()` and
`math::one()` are the type their result is used as (`let z: f64 =
math::zero()`, or a function's own `'a: Number + Singleton`).

A builtin that only walks a collection takes any of the three the
runtime provides, a map standing for its values in key order:
`buffer::encode` and `decode`'s specs, `db::get_many`'s keys and
`db::batch`'s ops, sqlite's `params`, `json::write_many` and
`pack::write_many`; and `str::join`, `str::concat`, `sys::join_path`,
`mean` and `buffer::concat` take one value or a collection of them. A
struct's field (a widget's `items` or `rows`, http headers, a process's
`args`) is an array: `C::to_array(c)` makes one of any collection.

```graphix,cases
ok str::join(#sep: ",", "a", [<"b", "c">], {1 => "d"})
ok buffer::encode([<`U8(u8:1)>])
no "CoreCollection<Encode> does not contain i64" buffer::encode(5)
```

`queuefn(#clock, f)` returns a wrapper with `f`'s signature and a
counting semaphore starting at one permit. Later trigger fires release
waiting invocations or bank permits; unused permits accumulate, so later
calls can run without a new trigger. A wrapper site releases one call per
runtime cycle. `#count: &mut depth` observes queued invocations.

`array`: map filter filter_map fold flatten find find_map concat push
window(#n, arr, @v) len iter iterq sort sort_by reverse rotate enumerate
zip unzip (`window`'s second argument is the array windowed, usually `t ~
data`, and its values after it are variadic). `sort_by(#dir, #numeric, a,
|x| key)` compares the keys alone and keeps equal keys in order, so rows
that hold functions sort: `array::sort_by(rows, |r| r.age)`. `filter_map`'s
callback returns `` [`Keep('b),
null] ``: `null` drops the element and `` `Keep(v) `` keeps `v`, a null
included; a bare `v` is refused. `|x| select x { null as _ => null, v =>
`Keep(v) }` over `[1, null, 2]` gives `[1, 2]`. `list`
(the same over `List<'a>`, plus `cons head tail uncons nth take drop
to_array from_array ..`), `map`, `str` (`contains split trim replace
join len parse ..`), `re`, `rand`, `db` (an embedded key-value store:
`open`, `tree`, `get`, `insert`, cursors, transactions, subscriptions),
`sqlite` (`open`, `exec`, `query`, `begin` /`commit`), `hbs` (`render`,
handlebars templates), `args` (command-line parsing: `positional`,
`option`, `flag`, `command`, `parse`), `xls` (`sheets`, `read`), `audio`
(`open`, `track`, `send`, `effect::*` including JIT-fused `effect::custom`, `clock`, `clock_time`, `clock_ticks`, `tween`, `load`, `decode`, `from_pcm`, `slice`, `play`, `player`, `mock_render`).

`sys::time`: `timer(timeout: duration, repeat)` (the timeout is a
`duration`, never a bare number: `duration:500.ms`, or
`cast<duration>(secs)$` for a computed one; a finite
repeat count ends it; an arm's sleep pauses it), `after_idle(timeout, v)`,
`now(trigger)`, and the pure arithmetic `add`, `sub`, `add_dur`,
`sub_dur`, `diff`, `scale`. `sys::net`: `subscribe(path)`,
`publish(path, v)`, `rpc`, `callq`, `call`, `list`, `write`, every path a
`string`; an unselected arm tears a subscription or publication down and
abandons its rpc calls in flight. `sys::fs`, `sys::tcp`, `sys::tls`, `sys::process`
(`spawn`, `options`, `Proc`, `wait`), `http`. `json` and `toml`:
`read(string | bytes)` (async), `write_str` and `write_bytes` (pure);
`pack`: `read(bytes)` (async) and `write_bytes`. Pack and db values preserve
composite kinds (tuple, struct, variant, list, array and map), including
union members; abstract values still cross through `Cast`. A record written
before its type gained a nullable field reads it as null, and `pack::read`
drops a field the type no longer names (`#strict: true` refuses it). Older
unmarked data remains readable but cannot recover a kind that was erased.

A sync variadic builtin called with no positional argument is a compile
error (`str::concat()`); it could never fire.

## Mapping a file

`sys::fs::mmap(path)` is a file's contents as `bytes` that are its mapping,
read only: nothing is copied, a file larger than memory maps, and
`sys::io::cursor(bytes)` reads it as a stream. The bytes are the file's:
another process truncating it stops the program at the next read past
the new end (a bus error, no error value). Use it on a file nothing else
writes; `sys::fs::read_all_bin` copies.

## Memory streams

`sys::io::cursor(text)` reads a string or bytes as a stream and
`sys::io::cursor_mut(text)` is a file in memory (`Read`, `Lines`,
`Write`, `sys::fs::Seek`; `sys::io::take(c)` takes its contents);
`BufRead::fill(s, n)` shows the bytes a stream holds without taking them
(after one read of up to n bytes when it holds none) and
`BufRead::consume(s, n)` takes n of them. A `BufRead` is a stream the
runtime provides (a system stream, a cursor, another package's stream):
the Rust readers (`json::read`, `pack::read`, their `read_many`) take one,
and a Graphix type does not implement it. A type of your own that
implements `Read` becomes one by `sys::io::buffered(r)`: the call feeds the
stream from `r` and must stay awake while it is read, so wrap it once,
outside any arm that sleeps, and read it through the stream only.

```graphix,cases
no "BufRead is a stream the runtime provides" type M = Abstract<i64>; impl sys::io::BufRead for M { let fill = |s, n| buffer::from_string("x"); let consume = |s, n| null }; 0
ok let r: Result<i64, json::ReadError> = json::read(sys::io::cursor("1")); r
```

## Line reader retries

An io failure is `sys::io::IOError`, `` `IOError(kind, text) ``, never a
bare string: the kind is `` [`NotFound, `PermissionDenied,
`AlreadyExists, `TimedOut, `Closed, `InvalidInput, `Other] ``, tested as
`` select e.0 { `IOError(`NotFound, _) => .., `IOError(_, why) => .. } ``
(`e` from `error as e`). Write the type by its name
(`Result<string, sys::io::IOError>`).

Every reader answers `` `Eof `` at the end of its stream, in its own
value: `Read::read`, `read_exact` and `BufRead::fill` are `[bytes, `Eof]`
(never empty bytes), `Lines::lines` is `[string, `Eof]` and
`lines_batched` `[Array<string>, `Eof]`, so a reader's consumer selects:
`` select line { `Eof => .., string as l => .. } ``. `read_all` and
`read_all_str` answer at the end; `json::read` of one value answers
`` `Eof `` as its error. `sys::io::Lines::lines` and `lines_batched` end
at `` `Eof `` or an error.
Re-delivering the same handle afterward, or after a seek/TLS upgrade,
starts reading at its current position. Seek explicitly before rereading
a file from the beginning; re-delivery does not rewind. A delivery while
the same reader is active leaves it running.

## RPC calls

`sys::net::callq(path, args)` is the usual call: its result is the
reply or an error, with no id. Each fire of an argument starts a call at
once, any number run side by side, and the answers come in the order the
calls were made, one a cycle (an early answer waits for the earlier
calls'). Nothing aborts a `callq` call; an arm's sleep drops its calls in
flight and the answers waiting behind them. A fan-out over `callq` can run
in parallel; one over `call` runs in order.

`sys::net::write(path, v)` writes when `v` FIRES. Its path is where the
value goes and is no event: a path that fires again unchanged writes
nothing, so a handler written `|c| write(c ~ p, 1)` writes once and goes
dead. Sample the value (`write(p, c ~ 1)`) or clock the handler (`|c| on
c { write(p, 1)$ }`).

A tcp server is `sys::tcp::serve(#addr, #handler: |c: TcpStream| ..)`:
an instance of the handler a connection, with state of its own, and
there is no `listen` or `accept`. The stream is the program's: the
handler's values end nothing, and its instance lives until the stream is
CLOSED (`Close::close(c)`), so a handler that never closes holds its
connection until the server stops. Answer lines in a `seqq` and close in
the reader's `` `Eof `` arm, which is the client leaving: `` seqq let
line = Lines::lines(c)$ { select line { `Eof => Close::close(c)$, string
as l => Write::write_exact(c, ..)$ } } ``. A handler may hand its stream
on (`conns <- c`). `server_addr(s)` is the bound address (serve at port 0
for a free one).

A request handler (`http::serve`'s `#handler`, `sys::net::rpc`'s `#f`) is
called once a request, each call an activation of its own, and the
request is answered by the reply's first fire. A reply that does not
derive from the request never fires, and the request times out with no
error: write `|req| req ~ reply`, and raise a constant error as
``error(req ~ `Bad)?``. A reply that reads a field of the request, or
selects on it, fires with it.

An http body that arrives (`resp.body`, a handler's `req.body`) is a
stream, `http::Body`, never text: `Read::read_all_str(resp.body)` is the
whole of it as text (`Read::read_all` as bytes; both are methods of
every `Read`), and
`json::read(resp.body)`, `json::read_many`, `Lines::lines` read it as it
comes. `request` answers with the head, before the body, and its
`#max_body: n` makes a read of the body past `n` bytes an error (no
bound unless said: give one where a body is read whole); `http::get` and
`http::rest::*` take it too. A body that goes
out (a reply's `body`, `request`'s `#body`, `rest::post`/`put`/`patch`'s
`#body`) is `bytes`, a `string`, or anything `sys::io::Read`, sent as it
is read: a file, a cursor, a reader of your own.

`sys::net::list(path)` and `list_table(path)` list again every second by
default, from the first time `path` fires: in a select arm or a callback
entered after the program starts, pass the path sampled on the bind,
`list(k ~ path)`.

`sys::net::call(path, args)` is `(RpcId, result)`: take the pair, `let
(_, r) = sys::net::call(..)`, or its `.1`. Each fire of an argument
starts a call, and calls run side by side: each answers once, its reply,
an error or `` `Aborted ``, in the order the answers come, one a cycle,
tagged with its id. Name a call with `#id: id` (`let id =
sys::net::call_id(e)` mints a fresh id at each fire of `e`) and a new call
under that id replaces the one still in flight, which answers
`` `Aborted ``: one id for a search box keeps only the latest query.
`sys::net::abort_call(id)` aborts a call from anywhere. Aborting stops the
wait, not the server: its handler still runs. An arm's sleep abandons its
calls silently (no `` `Aborted ``); the last completed result survives,
and waking sends nothing. To observe a result, keep the call outside a
sleeping arm or in a seq step that waits for it.

## Claims

```graphix,cases
no "[null, `Keep('b: unbound)] does not contain i64" array::filter_map([1], |x| x)
ok array::filter_map([1, null, 2], |x| select x { null as _ => null, v => `Keep(v) })
ok let v = 1; let data = [1.0]; array::window(#n: 60, v ~ data, cast<f64>(v)?)
ok let rows = [{age: 3, f: |x: i64| x}]; array::sort_by(#dir: `Descending, rows, |r| r.age)
no "Ordered" array::sort_by([1, 2], |x| |y: i64| y + x)
ok array::reverse([1, 2, 3])
```
