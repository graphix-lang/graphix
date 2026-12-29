# Generics: type variables and what stays generic

What the check enforces of a function's signature, of a call's arguments
and of a function held as a value.

## Declared variables

A declared type variable must appear in the signature: on a parameter,
the return type, the throws, or in the bound of another declared
variable that does (never the bound of an enclosing definition's
variable). `'a: Number |x: i64| -> i64 { let v: 'a = 1; x }`
is refused (no call could choose `'a`), and so is a written
`fn<'a: Number>(x: i64) -> i64`. A bound may not name its own variable,
directly or through another's bound (`'a: [i64, Array<'a>]`, `'a: 'b,
'b: 'a`): bound it by a recursive type, `type T = [i64, Array<T>]` and
`'a: T`. It may name another declared variable, inside a union too
(`'x: Array<['a, null]>`). Each call picks a declared variable anew. A generic function cannot capture an
outer binding whose type is not yet decided (annotate that outer binding with a
type that holds every `'a`, such as the bound's type or `Any`); an unannotated
`let f = |..| ..` capturing an open outer binding is monomorphic.

```graphix,cases
no "declared but the signature does not hold" 'a: Number |x: i64| -> i64 { let v: 'a = 1; x }
no "declared but the signature does not hold" let f: fn<'a: Number>(x: i64) -> i64 = |x| x; f(1)
no "declared but the signature does not hold" let f = 'a: Number, 'z: Array<'a> |w: 'z| { let g = 'a: Any |x: 'z| -> i64 0; g(w) }; f([1])
no "bound names" 'a: [i64, Array<'a>] |x: 'a| x
no "bound reaches" 'a: 'b, 'b: 'a |x: 'a, y: 'b| x
ok let f = 'x: Array<['a, null]> |y: 'x| y; f([1])
ok let g = 'b: ['c, null] |s: 'c, x: 'b| -> 'b x; let f = |v: 'a, w: ['a, null]| g(v, w); f(1, 2)
no "a generic function cannot capture `y` whose type is not yet decided" let mut y = never(); let f = 'a: Number |x: 'a| -> 'a { y <- x; x }; (f(1), f(1.5))
ok let mut y: Number = never(); let f = 'a: Number |x: 'a| -> 'a { y <- x; x }; (f(1), f(1.5))
no "y is i64 and cannot hold 'a" let mut y: i64 = never(); let f = 'a: Number |x: 'a| -> 'a { y <- x; x }; f(1)
ok let mut y: Number = never(); let f = 'a: Number |x: 'a| -> 'a { y <- x; x }; f(1)
```

A function written inside another names the outer one's variables, in its
parameters, return type and bounds alike, unless it declares the name
itself. One it declares is its own, whatever an outer bound names: inside
`'a: Number, 'z: Array<'a> |w: 'z|`, a `'a: Any |x: 'z, y: 'a| -> 'a`
returns its own `'a`, never an element of `x`. The outer one's variables
are those its signature writes: in a parameter, the return type, or a
bound of one of those, however many bounds deep.

```graphix,cases
ok let g = 'a0: Array<'a1>, 'a1: Array<'a2> |x: 'a0| { let f = |y: 'a2| y; f(x[0]$[0]$) }; g([["s"]])
no "does not contain i64" let g = 'a0: Array<'a1>, 'a1: Array<'a2> |x: 'a0| { let f = |y: 'a2| y; f(1) }; g([["s"]])
no "does not contain string" let f = 'z: Number |w: 'z| -> 'z { let g = 'b: Array<'z> |y: 'b| -> 'b y; let r = g(["s"]); w }; f(1)
ok let f = 'z: Number |w: 'z| { let g = 'b: Array<'z> |y: 'b| -> 'b y; g([w]) }; f(1)
ok let f = 'a: Number, 'z: Array<'a> |w: 'z| { let g = 'a: Any |x: 'z, y: 'a| -> 'a y; g(w, "s") }; f([1])
no "a call picks 'a" let f = 'a: Number, 'z: Array<'a> |w: 'z| { let g = 'a: Any |x: 'z, y: 'a| -> 'a x[0]$; g(w, "s") }; f([1])
```

## Return types

A return type that writes a type variable, declared or bare, takes a
value of that variable, and a value of its bound is not one, since a
call may pick a narrower type: `'a: Number |x: 'a| -> 'a 1` is refused.
So is `'a: {n: i64} |s: 'a| -> 'a {s with n: s.n + 1}`: an update's type
is a struct, as a literal's is. Drop the return type, or write the
body's (`-> {n: i64}`). Another variable is not that variable either:
`|x: 'a, y: 'b| -> 'a y`. A trait method's return is its trait's, so
there the body must change and the refusal names no return type.

```graphix,cases
no "drop `-> 'a`, or write the body's type, `-> i64`" let f = 'a: Number |x: 'a| -> 'a 1; f
no "drop `-> 'a`, or write the body's type, `-> { n: i64 }`" let f = 'a: {n: i64} |s: 'a| -> 'a {s with n: s.n + 1}; f
ok let f = 'a: {n: i64} |s: 'a| {s with n: s.n + 1}; f
ok let f = 'a: {n: i64} |s: 'a| -> {n: i64} {s with n: s.n + 1}; f
no "drop `-> 'a`, or write the body's type, `-> i64`" let f = |x: 'a| -> 'a 1; f
no "drop `-> 'a`, or write the body's type, `-> 'b`" let f = |x: 'a, y: 'b| -> 'a y; f
ok let f = |x: 'a, y: 'b| -> 'b y; f
no "does not contain i64" trait T { val m: fn<'b: Number>(self, x: 'b) -> 'b }; impl T for i64 { let m = |s, x| 1 }; T::m(1, 2)
```

A callback whose result writes the variable returns a value of it, each
call's own, in a definition and a trait method alike; held in a binding
of the bound's type it is a value of the bound.

```graphix,cases
ok let m = 'b: Number |s: i64, f: fn(x: i64) -> 'b| -> 'b f(s); let r: f64 = m(3, |x| 1.5); r
ok trait T { val m: fn<'b: [i64, null]>(self, f: fn(x: self) -> 'b) -> 'b }; impl T for i64 { let m = |s, f| f(s) }; let r: i64 = T::m(3, |x| x + 1); r
no "drop `-> 'b`, or write the body's type, `-> [i64, null]`" let f = 'b: [i64, null] |s: i64, f: fn(x: i64) -> 'b| -> 'b { let r: [i64, null] = f(s); r }; f
```

An unannotated parameter the declared result takes is of that variable,
from one arm or from several, and what a call passes there widens the
variable as an argument of `x: 'e` does.

```graphix,cases
ok let f = |x: 'e, c: bool, a, b| -> 'e select c { true => a, false => b }; f(1, true, 2, 3)
ok let f = |x: 'e, c: bool, a, b| -> 'e select c { true => a, false => b }; f(1, true, 2, "s")
no "i64 does not contain string" let f = |x: 'e, c: bool, a, b| -> 'e select c { true => a, false => b }; let r: i64 = f(1, true, 2, "s"); r
no "drop `-> 'e`, or write the body's type" let f = |x: 'e, c: bool, a| -> 'e select c { true => a, false => 1 }; f
```

## What a call decides

A call's arguments of one variable widen it: `f(1, "s")` over `|x: 'a,
y: 'a| -> 'a y` makes `'a` an `[i64, string]`, in any order, and the
result is that union. Two things refuse. A bound: `'a: Number` takes no
string. And a body that takes one type: arithmetic over the `[i64, f64]`
a call made is refused at the call, "cannot compute with [i64, f64]"
(cast one argument). A callback's parameter of the variable is the
widened type: an untyped lambda is given it, a written one must hold it
(`|v: [i64, string]|`). A variable only callbacks take, with no value
passed for it, is bottom, so callbacks over different types both fit.

```graphix,cases
ok let f = |x: 'a, y: 'a| -> 'a y; let n: [i64, null] = null; (f(1, n), f(n, 1))
ok let f = |x: 'a, y: 'a| -> 'a y; let r: [i64, string] = f(1, "s"); r
no "i64 does not contain string" let f = |x: 'a, y: 'a| -> 'a y; let r: i64 = f(1, "s"); r
no "Number does not contain string" let f = 'a: Number |x: 'a, y: 'a| -> 'a y; f(1, "s")
ok let f = 'a: Number |x: 'a, y: 'a| -> 'a y; f(1, 1.5)
no "cannot compute with [i64, f64]" let f = 'a: Number + Singleton |x: 'a, y: 'a| -> 'a x + y; f(1, 1.5)
ok let f = 'a: Number + Singleton |x: 'a, y: 'a| -> 'a x + y; f(1.0, cast<f64>(1)$)
ok let f = |x: 'a, y: 'a, k: fn(v: 'a) -> i64| -> 'a y; f(1, "s", |v| 0)
no "i64 does not contain string" let f = |x: 'a, y: 'a, k: fn(v: 'a) -> i64| -> 'a y; f(1, "s", |v: i64| 0)
ok let f = |x: 'a, y: 'a, k: fn(v: 'a) -> i64| -> 'a y; f(1, "s", |v: [i64, string]| 0)
ok let f = |g: fn(x: 'a) -> i64, h: fn(x: 'a) -> i64| 0; f(|x: i64| 0, |x: null| 0)
```

A value a type-directed operation makes (`str::parse`, `json::read`, a
cast) takes its type from what is asked of it: a parameter's written
type, an annotation, an operator, the annotation its call's result goes
to. It takes nothing from a sibling argument, so passed for a bare
variable it is refused, "the type 'b must be known here, an operation
reads it to know what to make: annotate where its result goes": annotate
the read, or the call's result. A function you write around the generic
one changes none of this: `w` below is annotated as `opt::or_default` is.

```graphix,cases
ok opt::or_default(str::parse("5")$, 0)
no "annotate where its result goes" let f = |x: 'a, y: 'a| -> 'a y; f(1, str::parse("1"))
no "annotate where its result goes" let f = |x: 'a, y: 'a, k: fn(v: 'a) -> i64| -> 'a y; f(str::parse("5"), 1, |v| 0)
ok let f = |x: 'a, y: 'a| -> 'a y; let p: [i64, Error<`ParseError(string)>] = str::parse("1"); f(p, 1)
ok let f = |x: 'a, y: 'a| -> 'a y; let r: [i64, Error<`ParseError(string)>] = f(str::parse("1"), 1); r
ok let w = |x, y| opt::or_default(x, y); let r: [i64, string] = w(str::parse("a")$, 1); r
```

## Unions in a signature

A signature may write a union of its type variables (`|x: ['a, 'b], y:
'a, z: 'b|`, `[Array<'a>, Array<'b>]`, two function types). A value
there waits for what decides the members, the call's other arguments
wherever they stand or what is asked of the result, and goes to the
member that holds it. A decided member takes no other type, so a
variable in such a union does not widen at it: `f(true, 1, "s")` is
refused, "goes to no member". A value two members could still take when
the check ends is refused ("could go to more than one member"): annotate
so one member takes it. In an impl, `self` is the impl's target, so
`[self, 'a]` in `impl T for i64` is `[i64, 'a]`.

```graphix,cases
ok let f = |x: ['a, 'b], y: 'a, z: 'b| -> (Array<'a>, Array<'b>) ([y], [z]); f("t", 1, "s")
no "a decided member takes no other type" let f = |x: ['a, 'b], y: 'a, z: 'b| -> (Array<'a>, Array<'b>) ([y], [z]); f(true, 1, "s")
ok type P<'p, 'q> = [Array<'p>, Array<'q>]; let f = |x: P<'a, 'b>, y: 'a, z: 'b| x; f([1], 1, "s")
ok type P<'p, 'q> = [Array<'p>, Array<'q>]; let f = |y: 'a, z: 'b, x: P<'a, 'b>| x; f(1, "s", [1])
no "does not contain Array<bool>" type P<'p, 'q> = [Array<'p>, Array<'q>]; let f = |x: P<'a, 'b>, y: 'a, z: 'b| x; f([true], 1, "s")
ok type P<'p, 'q> = [Array<'p>, Array<'q>]; let f = |x: P<'a, 'b>| -> (Array<'a>, Array<'b>) ([], []); let r: (Array<string>, Array<i64>) = f([1]); r
no "could go to more than one member" type F2<'p, 'q> = [fn(q: 'p) -> i64, fn(q: 'q) -> i64]; let h = |x: F2<'a, 'b>| x; let mk = |z| {fld: h}; let s = mk(0); let r = s.fld(|q: string| 1); 0
ok type F2<'p, 'q> = [fn(q: 'p) -> i64, fn(q: 'q) -> i64]; let h = |x: F2<'a, 'a>| x; let mk = |z| {fld: h}; let s = mk(0); let r = s.fld(|q: string| 1); 0
ok let f = |x: ['a, null]| 1; f
ok trait T { val m: fn(self, x: [self, 'a]) -> i64 }; impl T for i64 { let m = |s, x| 0 }; T::m(1, 2)
ok trait T { val m: fn(self, x: [i64, string]) -> i64 }; impl T for i64 { let m = |s, x: [self, 'c]| 0 }; T::m(1, "q")
```

A variable beside written members takes of an argument's primitive types
only those the written members do not: `x: ['a, null]` over a `[i64, null,
Array<i64>]` makes `'a` `[i64, Array<i64>]`, so a select over a `-> 'a`
result writes no null arm.

```graphix,cases
ok let f = |x: ['a, null]| -> 'a x$; let v: [Array<i64>, i64, null] = 1; select f(v) { i64 as i => i, Array<i64> as a => 2 }
no "pattern null will never match" let f = |x: ['a, null]| -> 'a x$; let v: [Array<i64>, i64, null] = 1; select f(v) { null as _ => 0, i64 as i => i, Array<i64> as a => 2 }
ok let f = 'a: Number |x: [['a, null], Array<i64>]| x; let v: [i64, null, Array<i64>] = 1; f(v)
```

A variable bounded by a union (`'a: [Array<i64>, Array<string>]`, `'a:
[Array<i64>, 'b]`), or a parameter or a `let` written as one, takes a
value still undecided (`[z]` over a `let mut z = never()`, `[]`): the value
waits, goes to the member that holds what it turns out to be, and is
refused if none does. An untyped lambda at a union
of function types is refused where no one member takes it as written
(`|x| x` at `[fn(x: i64) -> i64, fn(x: string) -> string]`): write its
parameter's type.

```graphix,cases
ok let f = 'a: [Array<i64>, Array<string>] |v: 'a| v; let mut z = never(); let r = f([z]); z <- 1; r
no "does not contain Array<bool>" let f = 'a: [Array<i64>, Array<string>] |v: 'a| v; let mut z = never(); let r = f([z]); z <- true; r
ok let f = 'a: [Array<i64>, Array<string>] |v: 'a| v; f([])
ok let f = 'a: [Array<i64>, Array<string>] |v: 'a| v; let e: Array<string> = []; f(e)
no "i64 does not contain f64" let f = 'a: [(i64, i64), (string, string)] |v: 'a| v; let mut z = never(); let r = f((z, 1)); z <- 2.5; r
ok let f = 'a: [Array<i64>, 'b] |v: 'a, w: 'b| v; let mut z = never(); let r = f([z], ["s"]); z <- "s"; r
ok let f = 'a: [Array<i64>, 'b] |w: 'b, v: 'a| v; f(["s"], ["x"])
ok let f = |x: [Array<i64>, Array<string>]| x; let mut z = never(); let r = f([z]); z <- "t"; r
ok let x: [Array<i64>, Array<string>] = []; x
no "does not contain fn(x: _) -> i64" let f = |k: [fn(x: i64) -> i64, fn(x: string) -> i64]| 0; f(|x| 0)
no "does not contain fn(x: _) -> _" let f = |k: [fn(x: i64) -> i64, fn(x: string) -> string]| k; f(|x| x)
ok let f = |k: [fn(x: i64) -> i64, fn(x: string) -> string]| k; f(|x: string| x)
```

## Unannotated parameters a select takes apart

An unannotated parameter a select takes apart is typed by its arms
(`select.md`), and the function is generic over what they leave open.
Slice patterns (`[h, t..]`, two arms that bind elements, a recursive
`len(t)`) make it one array over one element type, taken as `|x:
Array<'e>|` takes it. A part several arms bind (`([a, c, ..], b)`,
`([d], b)`, `([], b)`; `(1, b)`, `(2, b)`, `(_, b)`) is one type in
every arm, whichever arm a value takes: where arms use it as two (`b +
1` in one, `str::len(b)` in another) no argument fits. An arm that binds
a part whole beside arms that take it apart (`(1, b)` beside `` (2,
`A(x)) `` and `` (3, `B(y)) ``) leaves that part the union of their
shapes, which a wrapper's untyped parameter passes on.

```graphix,cases
ok let f = |x| select x { [h, t..] => h, [] => 0 }; (f([4, 5]), f(["a"]))
ok let f = |x: Array<'e>| select x { [h, t..] => h, [] => 0 }; f([4, 5])
ok let rec len = |x| select x { [h, t..] => 1 + len(t), [] => 0 }; len([1, 2])
ok let rec len = |x| select x { [<h, t..>] => 1 + len(t), [<>] => 0 }; len([<1, 2>])
ok let k = |x| select x { [h, t..] => h, [] => 0 }; let f = |g: fn(x: Array<i64>) -> i64, y| g(y); f(k, [1, 2])
ok let f = |s| select s { ([a, c, ..], b) => (a, b), ([d], b) => (b, d), ([], b) => (b, b) }; f(([1, 2], "q"))
ok let f = |s| select s { (1, b) => (b, 1), (2, b) => (b, 2), (3, b) => (b, 3), (_, b) => (b, 0) }; f((1, "q"))
no "string does not contain i64" let f = |s| select s { (1, b) => 0, (2, b) => b + 1, (3, b) => str::len(b), _ => 0 }; f((2, 5))
no "i64 does not contain string" let f = |s| select s { (1, b) => 0, (2, b) => b + 1, (3, b) => str::len(b), _ => 0 }; f((3, "x"))
ok let f = |s| select s { (1, b) => 0, (2, `A(x)) => x, (3, `B(y)) => str::len(y), (_, b) => 0 }; (f((1, `A(5))), f((3, `B("x"))))
ok let f = |s| select s { (1, b) => 0, (2, `A(x)) => x, (3, `B(y)) => str::len(y), (_, b) => 0 }; let h = |a| f((2, `A(a))); h(5)
ok let f = |s| select s { (1, b) => 0, (2, (x, y)) => x, (3, (x, y, z)) => x, (_, b) => 0 }; let g = |u| f((2, u)); g((5, 6))
```

## Bounds

A variable you write is one type each call picks, and its bound is
exactly what you write for it: `Any` where you write none, a bare `|y:
'c|` included. The body asks no more of it than that, and nothing is
added to the signature quietly, `Singleton` included. A comparison, an
ordering, a sort or a map key over a variable bounded by less than
`Discernible` or `Ordered` is refused, naming the bound to add ("add
Discernible to the bound of 'a"), inside a tuple, a struct or an
`Array<'a>` too. Dispatching a trait call over a union that holds a
declared variable (such as `['a, null]` or `[Array<'a>, null]`) tests
each member at runtime and cannot match a function, so it needs `NoFun`
("write 'a: Show + NoFun"): `NoFun` excludes functions in dispatch-tested
positions while admitting abstract types without `Cast` (`Data`,
`Concrete`, `PackData`, `JsonData` and `TomlData` all imply `NoFun`).
Arithmetic needs `Number + Singleton` and says so
("write 'a: Number + Singleton"). A call that takes a `Number`, or an
`i64`, is refused "Number does not contain 'c", naming the bound that
passes ("write 'c: Number"). A bound that implies what the body needs is
enough (`'c: Int` for `Number`, `Number` for an ordering). A declared
variable beside another type is never one type, whatever it declares:
`x + 1` over `x: 'a` is refused, as a call picks `'a`. To have the check
infer a bound, leave the parameter untyped: `|x, y| x + y` is generic
over one numeric type, and a comparison in such a body is judged at each
call.

```graphix,cases
no "Number does not contain 'c" let f = 'a: Number |x: 'a| -> 'a x; let g = 'c: Any |y: 'c| -> 'c f(y); g
no "Number does not contain 'c" let f = 'a: Number |x: 'a| -> 'a x; let g = 'c: [i64, string] |y: 'c| -> 'c f(y); g
ok let f = 'a: Number |x: 'a| -> 'a x; let g = 'c: Number |y: 'c| -> 'c f(y); g
ok let f = 'a: Number |x: 'a| -> 'a x; let g = 'c: Int |y: 'c| -> 'c f(y); g
no "write 'c: Number" let f = 'a: Number |x: 'a| -> 'a x; let g = |y: 'c| -> 'c f(y); g
no "write 'c: [i64, null]" let g = |x: [i64, null]| x; let f = |y: 'c| g(y); f(1)
no "write 'c: i64" let g = |x: i64| x; let f = |y: 'c| g(y); f(1)
ok let g = |x: i64| x; let f = 'c: i64 |y: 'c| g(y); f(1)
ok let g = |x: i64| x; let f = |y| g(y); f(1)
no "write 'a: Number + Singleton" let f = 'a: Any |x: 'a, y: 'a| -> 'a x + y; f
no "write 'a: Number + Singleton" let f = 'a: Number |x: 'a, y: 'a| -> 'a x + y; f
no "write 'a: Number + Singleton" let f = |x: 'a, y: 'a| -> 'a x + y; f
ok let f = 'a: Number + Singleton |x: 'a, y: 'a| -> 'a x + y; f
ok let f = |x, y| x + y; (f(1, 2), f(1.5, 2.5))
no "must be one type, but the declared variable 'a may differ" let f = 'a: Number + Singleton |x: 'a| -> 'a x + 1; f
ok let f = 'a: Number |x: 'a, y: 'a| x < y; f
no "add Ordered to the bound of 'a" let f = 'a: Any |x: 'a, y: 'a| x < y; f
no "add Discernible to the bound of 'a" let f = 'a: Any |x: 'a, y: 'a| x == y; f
no "add Ordered to the bound of 'a" let f = 'a: Any |x: 'a| array::sort([x]); f
no "add Discernible to the bound of 'c" let f = |x: 'c, y: 'c| x == y; f(1, 2)
ok let f = 'c: Discernible |x: 'c, y: 'c| x == y; f(1, 2)
no "add Ordered to the bound of 'c" let f = |x: 'c, y: 'c| x < y; let g = |q: i64| q; f(g, g)
no "add Discernible to the bound of 'a" let f = 'a: Any |x: 'a, y: 'a| (x, 1) == (y, 1); f
no "add Discernible to the bound of 'a" let f = 'a: Any |x: Array<'a>| uniq(x); f
ok let f = |x, y| x == y; (f(1, 2), f("a", "b"))
no "cannot compare i64 with string" let f = |x, y| x == y; f(1, "s")
no "must be Ordered here" let f = |x, y| x < y; let g = |q: i64| q; f(g, g)
no "write 'a: Show + NoFun" trait Show { val show: fn(self) -> string }; impl Show for null { let show = |x| "null" }; let f = 'a: Show |x: ['a, null]| Show::show(x); f
ok trait Show { val show: fn(self) -> string }; impl Show for null { let show = |x| "null" }; type C = Abstract<i64>; impl Show for C { let show = |c| "C([c.0])" }; let f = 'a: Show + NoFun |x: ['a, null]| Show::show(x); f(C(1))
no "write 'q: Display + NoFun" let f = 'q: Display |x: ['q, null]| Display::fmt(x); f
ok let f = 'q: Display + NoFun |x: ['q, null]| Display::fmt(x); type C = Abstract<i64>; f(C(1))
ok let f = 'a: NoFun |x: 'a| x; let g = 'b: Data |y: 'b| f(y); g(1)
no "must be NoFun here" let f = 'a: NoFun |x: 'a| x; f(|x: i64| x)
```

A typedef a signature applies writes its parameter's bound for the
variable it is applied to, alone or as a member of a union: under `type
W<'a: Number> = Array<'a>`, `|x: W<'b>|` is `'b: Number` with nothing
more written. It gives that bound and no other (arithmetic over `'b`
still needs `Singleton` written), and an annotation in the body that
applies one to a signature's variable asks more of it.

```graphix,cases
ok type W<'a: Number> = Array<'a>; let f = |x: W<'b>| array::len(x); f([1])
no "does not contain" type W<'a: Number> = Array<'a>; let f = |x: W<'b>| array::len(x); f(["s"])
ok type T<'a: Discernible> = Array<'a>; let f = |x: T<[i64, 'b]>, y: 'b| array::len(x); f([1], 2)
no "write 'b: Number + Singleton" type W<'a: Number> = Array<'a>; let f = |x: W<'b>, y: 'b| y + y; f([1], 2)
no "write 'b: Number" type W<'a: Number> = Array<'a>; let f = |x: 'b| { let v: W<'b> = [x]; 0 }; f(1)
```

A wrapper that passes its variable for a callee's bounded one declares
the callee's bound, or one that implies it, and a call of the wrapper is
held to it.

```graphix,cases
ok let g = 'b: Array<['c, null]> |x: 'b, s: 'c| -> 'b x; let f = |v: 'a, w: Array<'a>| g(w, v); (f(1, [2]), f("a", ["b"]))
no "write 'a: [i64, null]" let g = 'b: [i64, null] |x: 'b| -> 'b x; let f = |w: 'a| g(w); f(1)
ok let g = 'b: [i64, null] |x: 'b| -> 'b x; let f = 'a: [i64, null] |w: 'a| g(w); f(1)
no "[i64, null] does not contain string" let g = 'b: [i64, null] |x: 'b| -> 'b x; let f = 'a: [i64, null] |w: 'a| g(w); f("s")
no "[i64, null] does not contain 'a" let g = 'b: Array<[i64, null]> |x: 'b| -> 'b x; let f = 'a: Any |w: Array<'a>| g(w); f([2])
ok let g = 'b: Array<[i64, null]> |x: 'b| -> 'b x; let f = 'a: [i64, null] |w: Array<'a>| g(w); f([2])
ok let g = 'b: (['c, null], ['c, i64]) |s: 'c, x: 'b| -> 'b x; let f = |u, w: (['a, null], ['a, null])| g(u, w); f(1, (2, 2))
ok let f = 'a1: ['a3, Array<'b>], 'a3: ['a4, Array<'a4>], 'a4: ['a5, Array<'b>], 'a5: Array<i64>, 'b: Number |x: ('a1, 'a3, 'a4, 'a5)| x; f(([1], [], [], [1]))
```

A bound holds through a chain of bounds. Under `'a0: ['a1, null], 'a1:
['a2, null]` the argument that decides `'a0` is a value `'a1` must hold,
and so one `'a2` must hold: `'a2` is the union of it and what `x2: 'a2`
is passed. A bound on the inner variable refuses what reaches it through
the chain.

```graphix,cases
ok let f = 'a0: ['a1, null], 'a1: ['a2, null] |x0: 'a0, x1: 'a1, x2: 'a2| x2; let v: ([i64, null], i64) = (1, 1); f(v, (1, 1), (null, 1))
no "string does not contain ([i64, null], i64)" let f = 'a0: ['a1, null], 'a1: ['a2, null] |x0: 'a0, x1: 'a1, x2: 'a2| -> 'a2 x2; let v: ([i64, null], i64) = (1, 1); let r: string = f(v, (1, 1), "s"); r
ok let f = 'a1: ['a2, duration] |x0: 'a1, x2: Array<'a2>| x2; let w0: [null, string] = null; f(w0, ["s"])
no "i64 does not contain [null, string]" let f = 'a1: ['a2, duration] |x0: 'a1, x2: Array<'a2>| x2; let w0: [null, string] = null; let r: Array<i64> = f(w0, [1]); r
ok let f = 'x: Array<['a, null]> |y: 'x| y; let g = |u| f([u, [u]]); g(1)
no "Number does not contain string" let f = 'a: Array<'b>, 'b: Number |x: 'a| x; f(["s"])
```

A variable a written callback takes is held to that callback: with `|q:
string| 0` passed for `fn(q: 'c) -> i64`, in the parameter or in a bound
(`'a: fn(q: 'c) -> i64`), a wider `c: 'c` is refused. Annotate the
callback's parameter as wide as `c`, or leave it untyped.

```graphix,cases
no "string does not contain [i64, string]" let f = 'a: fn(q: 'c) -> i64 |v: 'a, c: 'c| c; let n: [i64, string] = 1; f(|q: string| 0, n)
ok let f = 'a: fn(q: 'c) -> i64 |v: 'a, c: 'c| c; let n: [i64, string] = 1; f(|q: [i64, string]| 0, n)
ok let f = |v: fn(q: 'c) -> i64, c: 'c| c; let n: [i64, string] = 1; f(|q| 0, n)
ok let f = 'a: Array<'c> |v: 'a, c: 'c| c; let n: [i64, string] = 1; f(["s"], n)
```

## Quantified function types

A function type with variables of its own (`fn<'a: Number>(x: 'a) ->
'a`, or a trait as a parameter's type inside a written function type,
`fn(c: Collection) -> i64`) stands only as a definition's signature: a
`.gxi` `val`'s type, a trait method's, a lambda's own declared
variables. As a parameter's type, a field, an element, a `let`
annotation, a typedef, a return type or anywhere else inside a type it
is refused: declare the variable on the definition, `'a: Number |f:
fn(x: 'a) -> 'a, x: 'a| f(x)`, write the parameter as a trait, `|c:
Collection| ..`, or bind the generic function with `let` and call it by
name.
A trait is no type inside a typedef either: bound a parameter by it.

```graphix,cases
no "type variables of its own" |f: fn<'a: Number>(x: 'a) -> 'a| 1
no "type variables of its own" let g: fn<'a: Number>(x: 'a) -> 'a = |x| x; g(1)
no "type variables of its own" let f = |g: fn(c: Collection) -> i64| 1; 1
ok let g = 'a: Number |f: fn(x: 'a) -> 'a, x: 'a| f(x); g(|x| x, 1)
ok let f = |c: Collection| 1; f
no "trait Sh used as a type" type T = Array<Sh>; trait Sh { val m: fn(self) -> i64 }; 0
no "trait Sh used as a type" trait Sh { val m: fn(self) -> i64 }; type T = Array<Sh>; 0
ok type T<'a: Sh> = Array<'a>; trait Sh { val m: fn(self) -> i64 }; impl Sh for i64 { let m = |s| 1 }; let v: T<i64> = [1]; v
```

## What stays generic

A function stays generic only where a binding names it directly: a `let`
or `let rec` of a lambda (`let f = |..| ..`, `let f = c ~ |..| ..`), a
`let` alias of a generic name (`let g = f`, `let g = c ~ f`), a `val`, or
a trait method. Each read of it is an instance of its own. Anything else
is one monomorphic instance, whose variables are what all its uses pass
between them: a lambda inside a struct, tuple, array, or block, a function
a call returns (`let h = mk(0)` over `let mk = |z| |x| x`), an element
bound by a `let` (`let g = fs[0]$`), a field of a struct (`s.g`), a
reference (`let r = &f`, then `(*r)(1)`), and a binding something writes
(`j <- ..`, `&mut j`). An unnamed lambda cannot declare type variables
(`'a`) or trait parameter bounds: bind it with `let` first. A second use
of a monomorphic instance at another type widens its variable: `(h(1),
h("s"))` checks, and `h`'s parameter is an `[i64, string]`. Only a body
that takes one type refuses it: arithmetic, "cannot compute with [i64,
f64]: both operands must be one numeric type". Each call of `mk` is an
instance of its own: `let a = mk(0); let b = mk(0)` takes `a(1)` and
`b(1.5)`. A select arm's name over members that hold lambdas is those
lambdas: `select t { (r, n) => r.f(v) }` over `({f: |x| x}, 1)` and
`({f: |y| y}, "s")` calls either one. The result of `|c, a, b| select c {
true => a, false => b }` over two functions is one function to call, and
the argument must fit both.

```graphix,cases
ok let f = |x| x + x; let j = f; (j(1), j(1.5))
ok let c = 1; let j = c ~ |x| x + x; (j(1), j(1.5))
no "cannot compute with [i64, f64]" let s = {g: |x| x + x}; (s.g(1), s.g(1.5))
no "cannot compute with [i64, f64]" let t = (|x| x + x, 0); (t.0(1), t.0(1.5))
no "cannot compute with [i64, f64]" let f = { let n = 1; |x| x + x }; (f(1), f(1.5))
ok let fs = array::map([1], |r| |x| x); let g = fs[0]$; (g(1), g("s"))
no "cannot compute with [i64, f64]" let fs = array::map([1], |r| |x| x + x); let g = fs[0]$; (g(1), g(1.5))
no "cannot compute with [i64, f64]" let mk = |z| |x| x + x; let h = mk(0); (h(1), h(1.5))
ok let mk = |z| |x| x + x; let a = mk(0); let b = mk(0); (a(1), b(1.5))
no "cannot compute with [i64, f64]" let mk = |z| {f: |x| x + x}; let j = mk(0).f; (j(1), j(1.5))
ok let f = |x| x; let r = &f; ((*r)(1), (*r)("s"))
no "cannot compute with [i64, f64]" let f = |x| x + x; let r = &f; ((*r)(1), (*r)(1.5))
no "cannot compute with [i64, f64]" let mut f = |x| x + x; let r = &mut f; (f(1), f(1.5))
no "i64 does not contain string" let mut f = |x| x; f <- |y: i64| y; f("s")
ok let f = sys::net::publish; f(never(), 10)
ok let k = |v| { let t = select v > 0 { true => ({f: |x| x}, 1), false => ({f: |y| y}, "s") }; select t { (r, n) => r.f(v) } }; (k(2), k(-2))
ok let pick = |c, a, b| select c { true => a, false => b }; let f = |x: i64| x; let g = |x: i64| x + 1; pick(false, f, g)(1)
no "string does not contain i64" let pick = |c, a, b| select c { true => a, false => b }; pick(false, |x: i64| x, |x: string| x)(1)
ok let pick = |c, a, b| select c { true => a, false => b }; pick(false, |x: i64| x, |x: [i64, string]| 0)(1)
```

A read of a declared variable's value (a call, `.x`, `.0`) takes its
declaration's bound: the variable is rigid in the body, so annotating a
binding does not help. Declare `'a: fn(x: i64) -> i64`, `'a: {x: i64}`
or `'a: (i64, i64)`, or write the type in its place.

```graphix,cases
no "does not contain 'a" let f = |a: 'a| a(1); f(|x| x + 1)
no "does not contain 'a" let f = 'a: Number |a: 'a| a(1); f(1)
ok let f = 'a: fn(x: i64) -> i64 |a: 'a| a(1); f(|x| x + 1)
no "Any has no field x" let f = 'a: Any |a: 'a| a.x; f({x: 1})
ok let f = 'a: {x: i64} |a: 'a| a.x; f({x: 1})
ok let f = 'a: (i64, i64) |a: 'a| a.0; f((1, 2))
ok let f = 'a: {x: i64}, 'b: {x: i64} |c: bool, a: 'a, b: 'b| (select c { true => a, false => b }).x; f(true, {x: 1}, {x: 2})
no "has no field x" let f = 'a: {x: i64}, 'b: {y: i64} |c: bool, a: 'a, b: 'b| (select c { true => a, false => b }).x; f
```

A message prints one instance's function type without the `fn<'a: ..>`
header: a declared variable where it occurs with its state (`'a: unbound
within Number` before a use), an inferred one as the type its uses gave
it. Two instances are two variables, and in one message the second
prints numbered apart (`'a1`). The shell's `-:` line prints the header
for a generic binding alone; one instance nothing has called stands at
its variable's bound (`fn(x: Number) -> Number`), `_` with none.

```graphix,cases
no "does not contain fn(x: 'a: unbound within Number) -> 'a: unbound within Number" let id = 'a: Number |x: 'a| -> 'a x; let mk = |z| id; let h = mk(0); let n: i64 = h; n
no "does not contain fn(x: string) -> string" let mk = |z| |x| x; let h = mk(0); let r = h("s"); let n: i64 = h; n
no "does not contain fn(x: [i64, string]) -> [i64, string]" let mk = |z| |x| x; let h = mk(0); let r = (h(1), h("s")); let n: i64 = h; n
no "-> 'a: unbound within Number, fn(x: 'a1: unbound within Number) -> 'a1: unbound within Number)" let id = 'a: Number |x: 'a| -> 'a x; let mk = |z: i64| id; let h = mk(0); let k = mk(1); let n: i64 = (h, k); n
```

## Functions in data

A data literal (`{f: |x| x}`, `(|x| x, 0)`, `[|x| x]`) is monomorphic:
each lambda inside it is one instance shared by all reads of that data
binding. Bind a function directly with `let f = |..| ..` when you want
each use to instantiate independently.

```graphix,cases
no "i64 does not contain string" let s = {f: |x| x}; let t: {f: fn(x: i64) -> i64} = s; (t.f(1), s.f("a"))
ok let t = 1; let s = {f: |x| x}; seq t { (s.f(1), s.f("s")) }
ok let t = 1; let s = {f: |x| x}; seqq t { (s.f(1), s.f("s")) }
ok let s = {f: |x| x}; let h = {g: |k| seqq k { (s.f(1), s.f("s")) }}; h.g(1)
no "cannot compute with [i64, f64]" let t = 1; let mut s = {f: |x| x + x}; seq t { s <- {f: |x| x + x}; (s.f(1), s.f(1.5)) }
no "i64 does not contain string" let k = |p: {f: fn(x: i64) -> i64}| 0; let s = {f: |x| x}; let t = {a: s, b: k(s)}; t.a.f("x")
no "i64 does not contain string" let k = |p: {f: fn(x: i64) -> i64}| 0; let s = {f: |x| x}; let t = ({a: s, b: k(s)}); t.a.f("x")
```

Lambdas that meet in one value (an array's elements, a select's arms, a
name an or-pattern's alternatives share, a field read over two struct
shapes, an optional callback beside a lambda) are one function to call:
the argument must fit every one's parameter, so `|x| x` beside `|y| y +
1` takes `i64`. They meet uncalled whatever their types. Each keeps its
own labeled default when called directly: a direct call that leaves `#d`
out passes each its own, and one that passes `#d` must suit every body. A
function beside itself, or beside another bound generic function, is that
function.

```graphix,cases
ok let g = |cb: [fn(x: i64) -> i64, null], b: bool| { let h = select b { true => cb, false => |x| x + 1 }; select h { null as _ => 0, f => f(2) } }; g(null, false)
ok let b = true; let t = select b { true => `A(|x| x, 1), false => `B(|y| y + 1, "s") }; select t { `A(r, _) | `B(r, _) => r(2) }
no "i64 does not contain string" let b = true; let t = select b { true => `A(|x| x, 1), false => `B(|y| y + 1, "s") }; select t { `A(r, _) | `B(r, _) => r("s") }
no "string does not contain i64" let b = true; let t = select b { true => `A(|x: string| x, 1), false => `B(|y| y + 1, "s") }; select t { `A(r, _) | `B(r, _) => r(2) }
ok let b = 0; let t = select b { 0 => {f: |x| x, a: 1}, 1 => {f: |y| y + 1, b: 1}, _ => {f: |z| "[z]!", c: 1} }; t.f(1)
no "i64 does not contain string" let b = 0; let t = select b { 0 => {f: |x| x, a: 1}, 1 => {f: |y| y + 1, b: 1}, _ => {f: |z| "[z]!", c: 1} }; t.f("s")
ok let t = [|x| x, |w| w, |y: i64| y + 1, |z: string| "[z]!"]; array::len(t)
no "string does not contain i64" let t = [|x| x, |w| w, |y: i64| y + 1, |z: string| "[z]!"]; t[0]$(1)
ok let fs = [|#d = 1, x: i64| d + x, |#d = "q", x: i64| x]; fs[0]$(7)
no "i64 does not contain string" let fs = [|#d = 1, x: i64| d + x, |#d = "q", x: i64| x]; fs[0]$(#d: "s", 7)
ok type P<'p, 'q> = [Array<'p>, Array<'q>]; let f = |y: 'a, x: P<'a, 'b>| x; let b = true; let g = select b { true => f, false => f }; g(1, ["s"])
ok type P<'p, 'q> = [Array<'p>, Array<'q>]; let f = |y: 'a, x: P<'a, 'b>| x; let f2 = |y: 'a, x: P<'a, 'b>| x; let b = true; let g = select b { true => f, false => f2 }; g(1, ["s"])
```

## Mutable bindings and genericity

Only bindings declared `let mut` (including `seq let mut`, `seqq let mut`,
`on let mut`, and `fresh let mut`) may be written with `<-` or borrowed with
`&mut`. A `let mut` binding is never generalized — every use shares one
monomorphic type, decided by its initializer and all writes to it. Generic
`let` bindings are always immutable, so a later write or `&mut` to one is
refused. Direct writes (`<-`) and `&mut` are restricted to bindings declared
in the same module, so another module's `val` cannot be written directly at
all (export a `&mut` or a setter function instead). A written type
holds: `let mut (a, b): (i64, i64) = ..` takes only an `i64` into `a`, by
`<-` or through `&mut`.

## A generic function at a written function type

A generic function held at a written function type (an annotated `let`,
a callback parameter, a field, a write) is one instance there: its
variable is the union of what the type's positions write for it, and a
bound refuses a position outside it. A result of the variable is then
declared as wide as its parameters (`fn(b: i64, k: string) -> [i64,
string]` for `|b: 'y, k: 'y| -> 'y k`), and a callback of it as wide as
the values.

```graphix,cases
ok let f = |b: 'y, k: 'y| 0; let g: fn(b: i64, k: Any) -> i64 = f; g(1, 2)
ok let f = |k: 'y, b: 'y| 0; let app = |h: fn(k: Any, b: i64) -> i64| h(2, 1); app(f)
no "i64 does not contain [i64, null]" let f = |b: 'y, k: 'y| -> 'y k; let g: fn(b: i64, k: [i64, null]) -> i64 = f; g(1, null)
ok let f = |b: 'y, k: 'y| -> 'y k; let g: fn(b: i64, k: string) -> [i64, string] = f; g(1, "s")
ok let f = |b: 'y, k: 'y| -> 'y k; let s: {g: fn(b: i64, k: string) -> [i64, string]} = {g: f}; s.g(1, "s")
no "string does not contain i64" let f = |b: 'y, k: 'y| -> 'y k; let mut g: fn(b: i64, k: string) -> string = never(); g <- f; g(1, "s")
no "i64 does not contain string" let f = |b: 'y, k: 'y, c: fn(v: 'y) -> i64| c(k); let g: fn(b: i64, k: string, c: fn(v: i64) -> i64) -> i64 = f; g(1, "s", |v| 7)
ok let f = |b: 'y, k: 'y, c: fn(v: 'y) -> i64| c(k); let g: fn(b: Any, k: i64, c: fn(v: Any) -> i64) -> i64 = f; g(1, 2, |v| 7)
ok type L<'a> = [`Nil, `Cons('a, L<'a>)]; let f = |k: 'y, l: L<'y>| -> 'y k; let g: fn(k: [i64, null], l: L<i64>) -> [i64, null] = f; g(null, `Nil)
ok let g = 'b: [i64, null] |x: 'b| { let h: fn(s: i64, v: 'b) -> i64 = |s: 'a, v: ['a, null]| 0; h(1, x) }; g(null)
no "Number does not contain string" let f = 'a: Number |x: 'a| -> 'a x; let g: fn(x: string) -> string = f; g("s")
```

## Labeled defaults

A lambda's labeled default is its own: a direct call that leaves the label
out passes it, and one that passes the label must suit the body. A default
may read an enclosing function's parameter (`|z| { let g = |#d = z, x|
(d, x); g }`).

```graphix,cases
ok let f = |#d = 1, x: i64| cast<string>(d)$; (f(7), f(#d: "s", 7))
no "i64 does not contain string" let f = |#d = 1, x: i64| d + x; f(#d: "s", 7)
ok let mk = |z| { let g = |#d = z, x| (d, x); g }; let h = mk(1); (h(2), h(#d: "s", 3))
ok let f = |z: 'a| { let g = |#d: 'a = z, y: i64| d; g(1) }; f
```

Defaulted labels (`?#`) are only omitted on direct calls, and matched only
at a top-level declaration (`val` or a direct annotated `let`). Passing a
defaulted-label function where a function type omits the label or keeps it
optional is refused (wrap the direct call in a lambda); passing it where
the label is required (`#d`) is allowed because every call supplies it.

```graphix,cases
no "defaults are only allowed on direct calls" type W<'z> = {cb: fn(?#d: 'z, x: i64) -> string}; let mk = |j: i64| -> W<'z> {cb: |#d = 1, x: i64| cast<string>(d)$}; mk(0).cb(7)
no "defaults are only allowed on direct calls" let f = |#d = 1, x: i64| d + x; let apply = |g: fn(x: i64) -> i64| g(7); apply(f)
ok let f = |#d = 1, x: i64| d + x; let apply = |g: fn(x: i64) -> i64| g(7); apply(|x| f(x))
ok let f = |#d = 1, x: i64| d + x; let apply = |g: fn(#d: i64, x: i64) -> i64| g(#d: 2, 7); apply(f)
ok let f: fn(?#d: i64, x: i64) -> i64 = |#d = 1, x: i64| d + x; (f(7), f(#d: 2, 7))
ok let mk = |j: i64| {cb: |#d = 1, x: i64| cast<string>(d)$}; mk(0).cb(#d: "s", 7)
ok let mk = |k: i64| |#d = error(`E)?, x: i64| d + x; { catch(e) 0; mk(0)(7) }
ok let mk = |k: Result<i64, 'e>| |#d = k?, x: i64| d + x; { catch(e) 0; mk(error(`E))(7) }
```

## Abstract comparisons

An abstract's `Eq` implementation bypasses representation checks for equality
only; `Ord` bypasses them for ordering only. Without the relevant implementation,
its representation must satisfy `Discernible` or `Ordered`, respectively.

```graphix,cases
no "implement Ord for it" type T = Abstract<fn(x: i64) -> i64>; let a = T(|x| x); a < a
ok type T = Abstract<fn(x: i64) -> i64>; impl Ord for T { let cmp = |a, b| `Equal }; let a = T(|x| x); a < a
no "implement Ord for it" type T = Abstract<fn(x: i64) -> i64>; impl Eq for T { let eq = |a, b| true }; let a = T(|x| x); a < a
no "implement Eq for it" type T = Abstract<[fn(x: i64) -> i64, fn(s: string) -> string]>; impl Ord for T { let cmp = |a, b| `Equal }; let a = T(|x: i64| x); a == a
ok type T = Abstract<[fn(x: i64) -> i64, fn(s: string) -> string]>; impl Eq for T { let eq = |a, b| true }; let a = T(|x: i64| x); a == a
```

## Recursive typedefs

A recursive typedef recurses through a constructor (`type T = [i64, T]`
is refused) and passes its parameters on as they are: one that applies
itself to a parameter wrapped in a constructor, a nested datatype
(``type N<'a> = [`Nil, `Cons('a, N<Array<'a>>)]``, `P<('a, 'a)>`), is
refused at its definition, naming the parameter, directly or through
other typedefs. Passing a parameter to another position, replacing it
with a closed type, or adding union members to it is fine, written out
or through an alias (`U<Opt<'a>>` over `type Opt<'a> = ['a, null]`, an
alias of an alias, `type I<'b> = 'b`). The alias stands above the
recursive type or below it and bounds no parameter, or the refusal names
it (a name the module declares is that type throughout it); one
with a constructor around its parameter (`type R<'b> = Array<'b>`) grows
the type as the constructor does. A function over such a type names the
tail's type to recurse into it (a `let rec` is one instance), in either
spelling: `|v: U<Opt<'a>>|` is `|v: U<['a, null]>|`.

```graphix,cases
no "refers back to itself" type T = [i64, T]; 1
no "grows its parameter 'a" type N<'a> = [`Nil, `Cons('a, N<Array<'a>>)]; 1
no "grows its parameter 'b" type A<'a> = [`N, `C(B<'a>)]; type B<'b> = A<Array<'b>>; 1
ok type S<'a, 'b> = [`Nil, `C('a, S<'b, 'a>)]; 1
ok type K<'a> = [`Nil, `C('a, K<Array<i64>>)]; 1
ok type U<'a> = [`Nil, `C('a, U<['a, null]>)]; 1
ok type I<'b> = 'b; type U<'a> = [`Nil, `C('a, U<I<'a>>)]; 1
ok type Opt<'b> = ['b, null]; type Two<'b> = Opt<Opt<'b>>; type U<'a> = [`Nil, `C('a, U<Two<'a>>)]; let u: U<i64> = `C(1, `C(null, `Nil)); u
no "grows its parameter 'a" type R<'b> = Array<'b>; type U<'a> = [`Nil, `C('a, U<R<'a>>)]; 1
ok type U<'a> = [`Nil, `C('a, U<Opt<'a>>)]; type Opt<'b> = ['b, null]; 1
ok type U<'a> = [`Nil, `C('a, U<Result<'a, `E>>)]; type Result<'b, 'c> = ['b, 'c, null]; 1
no "grows its parameter 'a" type N<'a> = [`Nil, `Cons('a, Result<'a, `E>)]; type Result<'a, 'b> = [N<Array<'a>>, 'b]; 1
no "through Num, which bounds a parameter" type Num<'b: Number> = ['b, null]; type U<'a: Number> = [`Nil, `C('a, U<Num<'a>>)]; 1
ok type Opt<'b> = ['b, null]; type U<'a> = [`Nil, `C('a, U<Opt<'a>>)]; let rec go = |v: U<Opt<'a>>, n: i64| -> i64 select v { `Nil => n, `C(_, t) => go(t, n + 1) }; let u: U<Opt<i64>> = `C(1, `C(null, `Nil)); go(u, 0)
ok type Opt<'b> = ['b, null]; let f = |x: [Opt<'a>, null]| -> Opt<'a> x; f(1)
ok type Opt<'b> = ['b, null]; let f = |x: [Opt<'a>, i64, null]| -> [Opt<'a>, i64] x; f(1)
ok type Opt<'b> = ['b, null]; let f = 'a: Number |x: [Opt<'a>, string]| x; let v: [Opt<i64>, string] = 1; f(v)
```
