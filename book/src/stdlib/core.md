# Core

`print`, `println`, and `log` produce a `null` event after processing each
message. This acknowledgement lets a `seq` step advance, including when
the same message is printed again. Changing only the destination produces
no acknowledgement. If an enclosing expression should produce nothing,
end its block with `never()` explicitly.

```graphix
{{#include ../../../stdlib/graphix-package-core/src/graphix/mod.gxi}}
```

## core::buffer

The `buffer` submodule provides functions for working with raw bytes:
conversion between bytes and strings/arrays, concatenation, and a
flexible binary encode/decode system with control over endianness and
variable-length encoding.

```graphix
{{#include ../../../stdlib/graphix-package-core/src/graphix/buffer.gxi}}
```

## core::math

The `math` submodule wraps Rust's `f64` math intrinsics (trigonometric,
hyperbolic, exponential, logarithmic, power, rounding, comparison,
predicate, and angle-conversion routines) plus the standard
mathematical constants. Argument and result conventions match
`std::f64`: angles are in radians, NaN propagates through arithmetic,
and `min`/`max` return the non-NaN operand when one input is NaN.

`abs`, `signum`, `min`, `max`, `clamp` and `pow` take any one numeric
type (`math::abs(-3)`, `math::pow(2, 10)`); `zero` and `one` produce any
concrete numeric type; the rest are `f64` only. For
`min` and `max` over any number of arguments of any ordered type, use
the top-level functions in `core`. The sum and product of a collection
are `Collection`'s methods (`array::sum(a)`, `list::product(l)`).

```graphix
{{#include ../../../stdlib/graphix-package-core/src/graphix/math.gxi}}
```

## core::opt

The `opt` submodule provides combinators for working with optional
values — graphix's `Option<'a>` is just the structural union
`['a, null]`, and these functions mirror the most useful parts of
Rust's `std::option::Option` API in a reactive setting.

The plain combinators (`or`, `and`, `zip`, …) are strict, like `&&`
and `||`: they produce once every argument has a value, so
`opt::or(a, b)` waits for `b` even when `a` is not null. To decide from
the first alone, select on it: `select a { null => b, v => v }`.
`contains(v, x)` is that select already: a null `v` answers `false`
without waiting for `x`.

The higher-order combinators (`map`, `flat_map`, `filter`, `or_else`,
`ok_or_else`, `is_some_and`, `is_none_or`) are written over `select v`
and follow `select` arm and sleep semantics: `map`, `flat_map`,
`is_some_and`, and `is_none_or` pass each non-null input to `f` (and
sleep the arm when `v` becomes `null`), while `filter` pairs an async
predicate's verdict with the current `v` and `or_else`/`ok_or_else` take
a zero-argument fallback — see the per-function notes below.

```graphix
{{#include ../../../stdlib/graphix-package-core/src/graphix/opt.gxi}}
```
