# Let Binds

Let bindings introduce names that are visible in their scope after they are
defined.

```graphix,refused
// compile error x isn't defined yet
let x = 2 + 2 + x;
// ok
let y = x + 1
```

```text
$ graphix test.gx
Error: in file test.gx

Caused by:
    0: at: line: 2, column: 17 in file test.gx, in: x
    1: x not defined
```

The same name can be used again in the same scope, it will shadow the previous
value.

```graphix
let x = 1;
// ok uses the previous definition
let x = x + 1;
// true
x == 2
```

You can annotate the binding with a type, which will then be enforced at compile
time. Sometimes this is necessary in order to help type inference.

```graphix,refused
// x may be null later, so its type is the union, though it starts as an i64
let x: [i64, null] = 1;
// compile time type error: string does not contain [i64, null]
let y: string = x;
```

```text
$ graphix test.gx
Error: in file test.gx

Caused by:
    0: at: line: 4, column: 1 in file test.gx, in: let y: string = x
    1: at: line: 4, column: 17 in file test.gx, in: x
    2: type mismatch string does not contain [i64, null]
```

You can use patterns in let binds as long as they will always match.

```graphix
// binds x to 3 and y to "hello"
let (x, y) = (3, "hello");
// true
x == 3;
// true
y == "hello"
```

You can mix type annotations with pattern matches

```graphix
let (x, y): (i64, string) = (3, "hello")
```

The annotation is each name's type, exactly as it is for a single name: `x`
above is an `i64`, so a `let mut` written this way takes no other type into
`x`.

## Mutable Bindings

Bindings are immutable by default. To update a binding later with
[connect](./connect.md) (`<-`) or take a writable reference to it (`&mut`),
declare it with `let mut`:

```graphix
let mut count = 0;
count <- count + 1;
count
```

`let mut` works with destructuring patterns too, making every name bound by the
pattern mutable:

```graphix
let mut (x, y) = (0, 1);
x <- x + 1;
y <- y + 2;
(x, y)
```

Only `let mut` bindings (including `seq let mut`, `seqq let mut`, `on let mut`,
and `fresh let mut`) can be written directly with `<-` or taken with `&mut`.
Non-`mut` `let` bindings, `let rec` bindings, function parameters, `select`
pattern bindings, and `catch`/`with` bindings are always immutable — copy one
into a `let mut` binding if you need local mutable state.

To document the public API of a module, use `///` documentation comments in
[interface files](../modules/interfaces.md). Documentation is displayed in the
shell during tab completion and made available by the LSP server.

## Comments

A `//` comment runs to the end of its line and belongs to whatever comes
next: write it on its own line directly above an expression, a `select`
arm, a method inside an `impl` block, a field of a struct literal, a
lambda parameter, or an item inside a `use` tree.

```graphix
// a counter, one step per cycle
let mut n = 0;
n <- n + 1;
select n {
  // nothing has happened yet
  0 => "waiting",
  // every later step
  k => "step [k]"
}
```

A comment may also end the line of an item in a list, after the item's
`;` or `,`: a statement, a `select` arm, a struct field, an array or tuple
element, a call's argument (labeled arguments included), a lambda
parameter, a use-tree item, a trait or impl method, or an interface item.
And comments may stand below the last item, above the bracket that closes
the list, or at the end of a file, a file of nothing but comments
included.

```graphix
let point = {
  x: 1, // across
  y: 2 // down
};
select point.x {
  0 => "origin", // nothing to do
  k => "at [k]"
  // every other column
}
```

A blank line between two comment lines stays part of the comment block,
as one blank line however many were written. One between a comment and
what it describes, or between an item and the comments below it, is not
kept.

A type definition's struct fields and union members take comments the
same way, through the fields and members of the types inside them too.
In a union only a variant or a named type takes one: the other members
print in a fixed order, so a comment could not stay beside them.

```graphix
type Config = {
  port: i64, // the listening port
  host: string
};
type Msg = [
  // begin a run
  `Start,
  `Stop
  // more to come
];
let c: Config = { port: 8080, host: "localhost" };
let m: Msg = `Start;
c.port
```

A comment anywhere else in a type, in an annotation, a type argument
(`Array<..>`), a variant's payload or a function type, is a parse error.
So is a comment anywhere else in a program: between an operator and its operand
(`x + // no`), after an opening bracket on its line, or inside a string's
`[..]` splice or an attribute's arguments, which print on one line; a
splice holds no `///` doc or `#[..]` attribute either. The rule is what
lets the parser keep every comment in the syntax tree, so tools that
rewrite a program (the formatter, the REPL echo) never lose one.
