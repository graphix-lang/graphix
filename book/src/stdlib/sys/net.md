# sys::net - Netidx Operations

The `sys::net` module provides publish/subscribe and RPC operations via
[netidx](https://netidx.github.io/netidx-book).

What arrives over netidx is unmarked `netidx::Value` data cast to the
expected Graphix type. A struct in the type asked takes the fields it
names and drops any other the sender gives, at every depth, so a
publisher or a server can grow a field without breaking the programs
that read it; `#strict: true` refuses one, with the cast's message.
That holds for a subscription, an rpc's reply (`call`, `callq`), an
rpc's arguments as its handler takes them (`rpc`) and a publication's
writes (`publish`).

Unlike `json`, `toml`, `pack`, and `db`, `sys::net` does not enforce a
disambiguated union bound (`JsonData`/`TomlData`/`PackData`): it stays
permissive (`Concrete` for reads, `Data` for writes) so Graphix programs
can read arbitrary unmarked values published by non-Graphix netidx services.
Because wire values carry no Graphix kind markers, a union whose members
share the same unmarked wire form — such as `[Array<i64>, (i64, i64)]`
(both are `Value::Array`) or `` [string, `A] `` (bare variant `` `A ``
writes as `"A"`) — is resolved on read by union cast priority and order
rather than preserving the sender's union arm (`[1, 2]` reads as
`(1, 2)`, and `` `A `` reads as `"A"`). When both sides are Graphix and
a union's members share a wire form, wrap them in distinct variant tags
(e.g. `` [`Default, `Named(string)] ``) to round-trip unambiguously.

```graphix,fragment
type Quote = {bid: f64, ask: f64};
let q: Quote = sys::net::subscribe("/market/acme")?;
let exact: Result<Quote, [`SubscribeError(string), `InvalidCast(string)]> =
    sys::net::subscribe(#strict: true, "/market/acme")
```

`sys::net::call` runs calls side by side. Each fire of its arguments
starts a call, named by `#id` (an id `call_id` minted) or by a fresh id,
and every call answers `(id, result)` once: its reply, an error,
or `` `Aborted ``. The answers come in the order they arrive, one a
cycle, so a fast call is never held behind a slow one. A new call cancels
nothing, except that a call under an id still in flight replaces that
call, which answers `` `Aborted ``. One id for a search box keeps only
the latest query in flight:

```graphix
let query = "graphix";
let search = sys::net::call_id(null);
let (_, reply) = sys::net::call(#id: search, "/local/search", {q: query});
let hits: Array<string> = reply$;
```

`sys::net::abort_call(id)` aborts the call in flight under `id` from
anywhere in the program: it answers `` `Aborted `` and its reply is
ignored. Aborting, replacing or abandoning a call stops the wait, not the
server: netidx has no cancel, so the handler still runs and its effects
still happen. When the select arm holding the call sleeps, its calls in
flight are abandoned and answer nothing. The last completed result
survives the sleep, and waking alone sends no request. When a result must
be observed, keep the call outside the sleeping arm or in a seq step that
waits for it.

`sys::net::callq(path, args)` is the common case: no id goes in or comes
out, and the answers come in the order the calls were made. Each fire of
an argument still starts a call at once, so any number run side by side,
but an answer that comes before an earlier call's waits for it, so a
call the server never answers holds every later answer. Each call
answers once, one a cycle: its reply or an error. Nothing can replace or
abort a `callq` call, so its result has no `` `Aborted ``. When its arm
sleeps, its calls in flight are abandoned and the answers waiting behind
them are dropped.

```graphix
let sku = "graphix-mug";
let price: f64 = sys::net::callq("/local/price", {sku})$;
```

`callq` shares nothing with other call sites, so a fan-out over it (an
`array::map` over requests, a server's handlers) can run in parallel.
`call` cannot: any site may name a call's id, so the calls of a fan-out
over `call` run in program order.

`sys::net::rpc` calls `#f` once for each call it serves, each an
instance of its own, and the call is answered by the reply's first
event. Calling `#f` is not an event, only its argument is: a reply that
does not derive from the arguments never fires, and the caller waits
until it times out. Write `|args| args ~ reply`, and raise a constant
error as ``error(args ~ `Bad)?``. A reply that reads a field of the
arguments, or selects on them, fires with them.

`sys::net::list` and `list_table` list again every second by default,
from the first time `path` fires. In a select arm or a callback entered
after the program starts, pass the path sampled on the event that enters
it, `list(k ~ path)`: over a path that stands, the default refresh
never starts.

```graphix
{{#include ../../../../stdlib/graphix-package-sys/src/graphix/net.gxi}}
```
