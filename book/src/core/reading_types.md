# Reading Type Signatures

Throughout this book and in the standard library documentation, you'll encounter function type signatures. This guide will help you understand what they mean. Don't try to memorize everything here - just use this as a reference when you encounter unfamiliar notation.

## Basic Function Signatures

The simplest function signature looks like this:

```graphix,sig
val double: fn(x: i64) -> i64
```

This breaks down into:
- `fn(...)` - this is a function
- `x: i64` - takes one parameter named `x` of type i64 (64-bit integer)
- `-> i64` - returns a value of type i64

Positional parameters in a function type may carry a name as well as a type (`x: i64`), or just a type (`fn(i64) -> i64`). When written, the name is documentation for the reader and is what your editor shows in hover and completion popups; it does not change the call (you still pass arguments positionally, in order).

Another example:

```graphix,sig
val concat: fn(a: string, b: string) -> string
```

Takes two strings, returns a string.

## Type Parameters (Generics)

Type parameters (like generics in other languages) are written with a single quote followed by an identifier: `'a`, `'b`, `'e`, etc.

### Simple Type Parameters

```graphix,sig
val identity: fn(x: 'a) -> 'a
```

This means: "takes a value of any type `'a` and returns a value of the same type `'a`". The `identity` function could work with integers, strings, or any other type.

```graphix,sig
val first: fn(a: Array<'a>) -> 'a
```

This means: "takes an array of any type `'a` and returns a single element of type `'a`". If you pass an `Array<string>`, you get back a `string`. If you pass an `Array<i64>`, you get back an `i64`.

### Multiple Type Parameters

```graphix,sig
val map: fn(a: Array<'a>, f: fn(x: 'a) -> 'b) -> Array<'b>
```

This function takes:
- An array of type `'a`
- A function that transforms `'a` into `'b`
- Returns an array of type `'b`

The types `'a` and `'b` can be the same or different.

## Optional Labeled Arguments

Arguments prefixed with `?#` are optional and labeled:

```graphix,sig
val text: fn(?#style: Style, content: string) -> Widget
```

This function can be called in two ways:

```graphix,fragment
// style uses default value
text("Hello");
// style is specified
text(#style: my_style, "Hello")
```

### Order Flexibility

Labeled arguments can be provided in any order, but must come before positional arguments:

```graphix,ignore
val widget: fn(?#width: i64, ?#height: i64, content: string) -> Widget

// All of these are valid:
widget("text")
widget(#width: 100, "text")
widget(#height: 50, #width: 100, "text")
widget(#height: 50, "text")
```

## Required Labeled Arguments

Arguments with `#` but no `?` are required but labeled:

```graphix,sig
val input_handler: fn(
    ?#enabled: &[bool, null],
    #handle: &fn(e: Event) -> [`Stop, `Continue],
    child: &Tui
) -> Tui
```

You must provide `#handle`, but it doesn't have to be in the first position. However, it must come before the unlabeled `&Tui` argument:

```graphix,fragment
input_handler(#handle: &my_handler, &my_widget)
```

## Variadic Arguments

The `@args` notation means a function accepts any number of arguments:

```graphix,sig
val and: fn(@args: bool) -> bool
```

You can call this with any number of booleans:

```graphix
and(true, false);
and(true, true, true, true, true)
```

### Variadic with Required Arguments

Sometimes a function requires at least one argument:

```graphix,sig
val max: fn(first: 'a, @args: 'a) -> 'a
```

The first `'a` is required, then any number of additional arguments of the same type.

Only a builtin takes a variadic argument: a lambda written in Graphix
with an `@args` parameter is refused.

## Reference Types

An ampersand `&` before a type means "reference to" rather than the value itself:

```graphix,sig
val text: fn(content: &string) -> Widget
```

This takes a *reference* to a string, not the string value directly.
Graphix values are immutable and shared already, so passing a large
struct or array by value copies nothing; references are for
**reactivity** — letting a consumer (such as a widget) read a changing
value without being rebuilt when that value updates, or (with `&mut`)
letting a function write back to a binding.

Create a reference with `&` and dereference (get the value) with `*`:

```graphix
let s = "Hello";
// r is a reference to s
let r = &s;
// v is the value "Hello"
let v = *r;
```

`&T` is read-only. A function that writes through a reference (`*r <- v`) takes `&mut T`, and you pass it `&mut x`:

```graphix
let set = |r: &mut i64, v: i64| *r <- v;
let mut x = 0;
// x becomes 1
set(&mut x, 1)
```

A `&T` parameter accepts a `&mut` too, and covers any narrower type: `&[i64, null]` accepts `&x` with `x: i64`. A `&mut T` must refer to exactly a `T`.

In function signatures, `&T` in a parameter position means the function expects a reference. In widget examples, you'll often see:

```graphix,fragment
block(#title: &line("My Title"), &my_widget)
```

The `&line(...)` creates a reference to the line, and `&my_widget` is a reference to the widget.

For a deeper dive, see [References](../udt/references.md).

## Error Types (throws)

When a function can throw errors, the signature includes `throws`:

```graphix,sig
val divide: fn(a: i64, b: i64) -> i64 throws `DivideByZero
```

This function returns `i64` if successful, but might throw a `DivideByZero` error.

### Multiple Error Types

A function can throw multiple error types:

```graphix,sig
val parse_and_divide: fn(num: string, denom: string) -> i64 throws [`ParseError, `DivideByZero]
```

### Generic Error Types

Often error types are parameterized:

```graphix,sig
val filter: fn(v: 'a, f: fn(x: 'a) -> bool throws 'e) -> 'a throws 'e
```

This means: the `filter` function itself doesn't throw errors, but if the function you pass to it throws errors of type `'e`, then `filter` will also throw those same errors.

A function type without `throws` throws nothing. A parameter written
`f: fn(x: 'a) -> bool` refuses a callback that can throw; write `throws
'e` to accept one and pass its errors on.

### Result Type

The `Result` type is a convenient way to represent success or error:

```graphix,fragment
type Result<'r: NoError, 'e> = ['r, Error<'e>]
```

So a function signature like:

```graphix,sig
val parse: fn(s: string) -> Result<i64, `ParseError>
```

Returns either an `i64` (success) or an `` Error<`ParseError> `` (failure).

The `NoError` bound says the success type holds no error itself, so the
error member is the only error in a result and `error as e` always picks
it out. `Result<[i64, Error<`A>], `B>` is refused; write the union of
the errors instead, `Result<i64, [`A, `B]>`.

See [Error Handling](./error.md) for complete details on working with errors.

## Set Types

Square brackets `[...]` denote a set type - the value can be any one of the types in the set:

```graphix,sig
val process: fn(x: [i64, string]) -> string
```

This function accepts either an `i64` or a `string`, and returns a `string`.

### Optional Types (Nullable)

The pattern `[T, null]` means "T or nothing":

```graphix,sig
val find: fn(haystack: Array<string>, needle: string) -> [string, null]
```

Returns a string if found, `null` if not found. This is aliased as `Option<T>`:

```graphix,sig
type Option<'a> = ['a, null];
val find: fn(haystack: Array<string>, needle: string) -> Option<string>
```

### Nested Sets

Types can nest arbitrarily:

```graphix,sig
val concat: fn(@args: [string, Array<string>]) -> string
```

This is `str::concat`: each argument is a string or an array of strings. The flexibility allows you to call:

```graphix
str::concat("a", "b", "c");
str::concat(["a", "b"], ["c", "d"]);
str::concat("a", ["b", "c"], "d")
```

### Function Constraints

Type variables in functions can have constraints:

```graphix,sig
val max: fn<'a: Ordered>(a: 'a, @args: 'a) -> 'a
```

This is the `max` from earlier with its constraint written out. It
says `max` takes one or more arguments of the same type and returns
that type, and that the type must be one whose values can be ordered.

### Auto Parameters

The compiler often infers type variables (and constrains them) by
itself during the type inference process.

if we compile a function with no type constraints, such as:

```graphix,repl
let f = |x, y| x + y
```

Its type will be something like:

```graphix,ignore
val f: fn<'a: Number + Singleton>(x: 'a, y: 'a) -> 'a
```

The compiler has inferred two properties here,

- both arguments are one type of number: arithmetic is
  `fn<'a: Number + Singleton>(x: 'a, y: 'a) -> 'a`, so `f(1, 2.5)` is
  refused (cast one side).
- the result is that same type.

`Singleton` says the type is one type, not a union of several. The
operands must be exactly one type: `x + 1` over `x: [i64, null]` is
refused (take the null off first, `x$ + 1`), and so is any arithmetic
over a type holding two numeric types, `[i64, f64]` or `Number`, even
`x * x`: its values would promote at runtime, so the result's type
would not say what it is. A call of `f` with two `[i64, f64]` values is
refused the same way, where it is called.

<!-- XCR claude for claude: [doc-drift/medium] This paragraph says any two numbers order
"by their value whatever their types", and polymorphism.md and the graphix-lang skill
say the same. Two numbers of different types that are equal in value order by their type
instead: with `n: i64 = 100` and `limit: f64 = 100.0`, `n < limit` is true and `n >=
limit` is false. The tie rule is ruled and keeps the order total, but no user document
states it, so a threshold test written from this text is silently wrong at the boundary.
State the rule in all three places, with the advice to cast one side. probe:
design/review-2026-12-26/repro/f-abi-mixed-number-tie.gx (f-abi-02) -->
<!-- 2026-12-31 gemini: Documented the equal-value mixed-number type-tag tie-break rule
(e.g. i64:100 < f64:100.0) and cast advice in book/src/core/reading_types.md,
book/src/functions/polymorphism.md, and ide/skills/graphix-lang/SKILL.md. -->
A comparison takes two operands where one's type holds the other's.
`x == 3` over `x: [i64, null]` and `` v == `Red `` over `` v: [`Green,
`Red] `` check, and so do two values of one union type, of which values
of different types are never equal (over two `[i64, f64]` values,
`i64:3 == f64:3.0` is false). An equality between two types that hold
neither, `1 == "b"` or an `i64` against an `f64`, is refused: the two
could never be equal. The orderings (`<`, `<=`, `>`, `>=`) take the same
operands, and any two numbers besides (`1 < 2.5`): every two values have
an order, numbers by their value, with equal-value numbers of different
types breaking ties by their type to keep the order total (`i64:100 <
f64:100.0` is `true` and `100 >= 100.0` is `false`, so cast one side
before mixed-type boundary comparisons). A function with a
comparison in its body is judged at each call, so `|x, y| x == y` called
with an `i64` and a `string` is refused where it is called.

Because unchecked arithmetic operators like `+` wrap on overflow, and
`/` and `%` return bottom on a zero divisor, rather than throwing, there
is no `throws` clause in the type signature. (A bottomed division is
logged on stderr by both the interpreter and JIT-compiled code.)

The shell prints the same signature, naming the inferred variable:

```graphix
〉f
-: fn<'a: Number + Singleton>(x: 'a, y: 'a) -> 'a
```

The `fn<>` header says what `'a` may be, one type of `Number`, and the
variable stands by its name wherever it occurs: both arguments and the
result are that one type.

## Putting It All Together

Let's decode some complex real-world signatures:

### Example 1: TUI Table Widget

```graphix,sig
val table: fn(
    ?#header: &[Row, null],
    ?#selected: &[i64, null],
    ?#row_highlight_style: &[Style, null],
    ?#highlight_symbol: &[string, null],
    rows: &Array<&Row>
) -> Tui
```

(a few of `table`'s labeled arguments; the rest have the same shape)

Breaking it down:
- `?#header: &[Row, null]` - optional labeled argument, reference to a Row or null
- `?#selected: &[i64, null]` - optional labeled argument, reference to the selected index
- `?#row_highlight_style: &[Style, null]` - optional labeled argument, reference to a Style
- `?#highlight_symbol: &[string, null]` - optional labeled argument, reference to the symbol string
- `rows: &Array<&Row>` - required positional argument, reference to array of row references
- `-> Tui` - returns a TUI widget

All parameters are references because the table needs to react to changes without rebuilding.

### Example 2: Filter Function

```graphix,sig
val filter: fn(v: 'a, pred: fn(x: 'a) -> bool throws 'e) -> 'a throws 'e
```

Breaking it down:
- `v: 'a` - a value of any type
- `pred: fn(x: 'a) -> bool throws 'e` - a predicate function that:
  - Takes the same type `'a`
  - Returns bool
  - Might throw errors of type `'e`
- `-> 'a` - returns the same type as input
- `throws 'e` - propagates any errors from the predicate

### Example 3: Queue Function

```graphix,sig
val queue: fn(#clock: Any, ?#flush: Any, ?#flush_before: [i64, null], v: 'a) -> 'a
```

Breaking it down:
- `#clock: Any` - required labeled argument of any type, just used as an event source
- `?#flush: Any` - optional labeled argument, an event that empties the queue
- `?#flush_before: [i64, null]` - optional labeled argument: when it is `n`, the
  values that arrived before the `n`-th are discarded
- `v: 'a` - a value of any type
- `-> 'a` - returns values of the same type

Call it like: `queue(#clock: my_timer, my_value)`

### Example 4: Array Map

```graphix,sig
val map: fn(a: Array<'a>, f: fn(x: 'a) -> 'b throws 'e) -> Array<'b> throws 'e
```

Breaking it down:
- `a: Array<'a>` - array of any type `'a`
- `f: fn(x: 'a) -> 'b throws 'e` - transformation function that:
  - Takes type `'a` (array element type)
  - Returns type `'b` (result element type)
  - Might throw errors of type `'e`
- `-> Array<'b>` - returns array of transformed type
- `throws 'e` - propagates errors from the transform function

## Quick Reference Table

| Notation | Meaning | Example |
|----------|---------|---------|
| `'a`, `'b`, `'e` | Type parameter (generic) | `fn(x: 'a) -> 'a` |
| `fn<'a: Bound>` | Constrained / inferred type parameter header | `fn<'a: Number + Singleton>(x: 'a, y: 'a) -> 'a` |
| `name: T`, `T` | Positional argument (name optional) | `fn(x: i64) -> i64`, `fn(i64) -> i64` |
| `?#param` | Optional labeled argument (its default is the lambda's, `\|#x: i64 = 0\| ..`) | `fn(?#x: i64)` |
| `#param` | Required labeled argument | `fn(#x: i64)` |
| `@args` | Variadic (any number of args) | `fn(@args: i64)` |
| `&T`, `&mut T` | Read-only / writable reference to type T | `fn(s: &string)`, `fn(n: &mut i64)` |
| `throws 'e` | Can throw errors of type 'e | `fn() -> i64 throws 'e` |
| `[T, U]` | T or U (set/union type) | `[i64, null]` |
| `->` | Returns | `fn(x: i64) -> string` |
| `Array<T>` | Array of T | `Array<string>` |
| `List<T>` | Singly linked list of T | `List<i64>` |
| `Map<K, V>` | Map with keys K, values V | `Map<string, i64>` |
| `Error<'e>` | Error containing type 'e | `` Error<`ParseError> `` |
| `Result<'r, 'e>` | Success 'r or Error 'e | `` Result<i64, `Err> `` |
| `Option<'a>` | Value 'a or null | `Option<string>` |

## Tips for Reading Signatures

1. **Start with the basics** - identify parameters and return type
2. **Look for type parameters** - they tell you about genericity
3. **Check for optional/labeled args** - they indicate flexibility in calling
4. **Note reference types** - important for reactivity
5. **Watch for throws** - you'll need error handling
6. **Don't panic at complexity** - break it down piece by piece

Remember: you don't need to memorize these patterns. As you use Graphix, you'll naturally become familiar with common signatures. This guide is here whenever you need a reminder!

## See Also

- [Fundamental Types](./fundamental_types.md) - Built-in types and type sets
- [Functions](../functions/overview.md) - Creating and using functions
- [Error Handling](./error.md) - Working with errors and the throws system
- [References](../udt/references.md) - Deep dive into reference types
- [User Defined Types](../udt/overview.md) - Structural typing and custom types
