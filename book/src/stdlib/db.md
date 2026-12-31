# db

The `db` module provides an embedded key-value database (backed by sled)
with ACID transactions, typed trees, cursors, and reactive subscriptions.
A transaction's commit is on disk when it answers. Database files persist
across program runs and Graphix builds; upgrading the executable does not
rewrite stored records.

Tree key and value types are tracked at both compile time and run time —
if a tree is reopened with different types, `db::tree` returns a `DbError`.

A tree orders and matches its keys by their stored bytes. For a key type
of one class (a primitive or a structural type) that is the language's own
order; a key of an abstract type is stored as its `Cast` data, so a custom
`Eq` or `Ord` on it does not reach the tree, and its `to_value` decides the
stored order. A tree keyed by `Any` or a union of different types may hold
keys of different types, and orders them by type first, in a fixed order
of the types (every `i64` before every `f64`, every `f64` before every
`bool`), where the language orders numbers by value and before every other
kind: iterating such a tree is not `array::sort`'s order.

## Interface

Stored values preserve tuple, struct, variant, list, and abstract kinds
(using compact 1-byte kind framing), and an abstract value carries its bare
type name beside its `Cast` data, so a key or a value of a union type reads
back as the member that wrote it, from a get, a cursor or a subscription.
It is converted only when no member could have written it, as when the
tree's type has changed since. Because the tag is the bare type name,
`db::tree` and `db::txn::tree` require `PackData`, which refuses a union
where two members could store the same value and mean different abstract
types of one name by it (such as ``[Id<`User>, Id<`Order>]`` or
`[ma::Id, mb::Id]`); wrap such members in distinct variants.

Older unmarked records remain readable when their tree metadata is
compatible, but an erased kind cannot be recovered at an ambiguous union.
In particular, a tuple written by a build that erased composite kinds
into a `[(i64, i64), Array<i64>]` value reads back as the array member.
Reopening the database with the same declared types does not detect this
change of member. Rewrite such records from a source that still knows
their original kind; upgrading Graphix alone cannot recover it.

```graphix
{{#include ../../../stdlib/graphix-package-db/src/graphix/mod.gxi}}
```

## db::cursor

Cursors iterate over tree entries reactively, advancing on each trigger.

```graphix
{{#include ../../../stdlib/graphix-package-db/src/graphix/cursor.gxi}}
```

## db::txn

Multi-tree ACID transactions, optimistic: an open transaction locks
nothing. Its reads see the trees as they stand and its own writes, and
its writes wait for the commit, which checks that every key it read
still holds what it read and applies the writes atomically, or fails
with `` `Conflict `` and applies none. A program that gets `` `Conflict ``
runs the transaction again. A commit is on disk when it answers; one that
was applied but whose flush failed answers `` `NotDurable ``, and is not
run again (`db::flush` retries the flush).

```graphix
{{#include ../../../stdlib/graphix-package-db/src/graphix/txn.gxi}}
```

## db::subscription

Reactive subscriptions fire when entries are inserted or removed.
`on_change` carries both, each key's in the order they happened, so a
copy of a tree follows it; every change a single write, batch, or
transaction commit makes to a tree arrives whole in one delivery.

```graphix
{{#include ../../../stdlib/graphix-package-db/src/graphix/subscription.gxi}}
```
