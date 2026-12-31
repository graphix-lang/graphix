# Structs

Structs allow you to define a type that groups any number of fields together as
one data object. The fields are accessible by name anywhere in the program. For
example,

```graphix,fragment
{ foo: string, bar: i64 }
```

defines a struct with two fields, `foo` and `bar`. `foo` has type `string` and
`bar` has type `i64`. We can assign a struct of this type to a variable, and
pass it around just like any other data object. For example,

```graphix,repl
let s = { foo: "I am foo", bar: 42 };
println("the struct s is [s]")
```

will print

```text
the struct s is {bar: 42, foo: "I am foo"}
```

## Names and Reserved Words

Field names may be any lowercase identifier — including reserved words
like `duration`, `string`, or `type`, which often appear in data
mirrored from outside. The primitive type names (`duration`, `string`,
`i64`, …) may also name *bindings* — `let` bindings, lambda
parameters, labeled arguments, and pattern binds — so field shorthand
and destructuring work with them like any other name. Position always
disambiguates: after `:` in an annotation they are types, as a literal
prefix (`duration:1.5s`) they are literals, in `Type as` patterns they
are type tests, and everywhere a value is expected they are ordinary
names.

```graphix
〉let duration: duration = duration:1.5s
〉let p = { duration, string: "label" }
〉p.duration
-: duration
duration:1.5s
```

Control keywords (`let`, `select`, `cast`, …) and the literal words
(`true`, `false`, `null`) still can't name bindings, and so can't
be used as field shorthand — write those fields explicitly
(`{ type: v }`, `x.type`). `bytes` is the one primitive that also can't
bind: its literal payload is base64, whose alphabet overlaps
identifiers, so an annotated `let bytes: T = v` would be ambiguous with
a literal pattern — as a field, `{ bytes: v }` and `x.bytes` work like
any other.

## Field References

Struct fields can be referenced with the .field notation. That is,

```graphix
〉s.foo
-: string
"I am foo"
```

A more complex expression that results in a struct, such as a function call,
takes `.field` the same way,

```graphix
〉let f = || s
〉f().foo
-: string
"I am foo"
```

A field can be read from a union of struct types when every member has that
field. The result has the union of their field types. The other fields may
differ, and the shared field need not have the same position in each struct.
A functional update over such a union replaces that field in every member.

## Mutability and Functional Update

Structs are not mutable, like everything else in Graphix. However, there is a
quick way to create a new struct from an existing struct with only some fields
changed. This is called functional struct update syntax. For example,

```graphix,fragment
{ s with bar: 21 }
```

Will create a new struct with all the same fields as `s` except `bar` which will be set to 21. e.g.

```graphix
〉{ s with bar: 21 }
-: { bar: i64, foo: string }
{bar: 21, foo: "I am foo"}
```

Notice that the type printed is the full type of the struct, this is because of structural typing.

A replaced field takes the replacement's own type, exactly as the same
field in a struct literal would, so an update can change a field's type.
`{ s with bar: null }` has `bar: null`, not whatever `s.bar` was. To keep
the wider type, annotate the binding:
`let t: {bar: [i64, null], foo: string} = { s with bar: null }`.

## Implementation

A struct is an array whose first element is the struct marker, a value
no data can hold that tells a struct apart from an array at run time,
followed by its fields as pairs, the field name being the first element
of the pair and the value the second. The pairs are sorted by field
name, and because of this it is not necessary to do any matching when
the field is accessed at run time, the index of the field reference is
pre computed at compile time, so field references are always O(1).
Because structs are array backed, they are also memory pooled, and so
making a new struct does not usually allocate any memory, but instead
reuses objects from the pool.

Unmarked netidx data (`sys::net`) carries no marker and writes a struct
as its sorted array of `[field, value]` pairs, so the field names travel
with the values and a `cast` or typed read rebuilds the struct. `json`
and `toml` write a struct as a JSON object or TOML table, and `pack` and
`db` preserve the struct kind marker directly on the wire.

The `cast` operator can cast an unsorted array of pairs where the first element
is a string to a struct type. For example,

```graphix
〉cast<{foo: string, bar: i64}>([["foo", "I am foo"], ["bar", 42]])$
-: { bar: i64, foo: string }
{bar: 42, foo: "I am foo"}
```

Structs along with `cast` can be used to communicate complex values over the
network as long as the two sides agree on what the type is supposed to be.
