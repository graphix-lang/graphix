# Packages

Graphix has a package system that lets you extend the language with new
built-in functions written in Rust and new modules written in Graphix. Packages
are the primary mechanism for adding functionality beyond what the standard
library provides.

## How Packages Work

Each package is a Rust crate named `graphix-package-<name>`. A package can
contain:

- **Rust built-in functions** that are callable from Graphix
- **Graphix source modules** (`.gx` and `.gxi` files) that provide a Graphix-level API
- **Dependencies on other packages** via Cargo

When you install or remove a package, the `graphix` binary is rebuilt with the
new set of packages compiled in. This means packages run at native speed with no
FFI or serialization overhead.

Packages can depend on other packages through normal Cargo dependencies.
For example, the `tui` package depends on `sys`. When you remove a
standard-library package, `graphix` cascades and also removes any
installed standard-library packages that depend on it (after asking, so
removing `sys` also removes `tui`; see [Using Packages](./using.md)).
If an installed third-party package depends on a standard-library
package you asked to remove, removal is refused until that third-party
package is removed. Cargo handles
the underlying build dependency graph automatically.

## The Standard Library as Packages

The standard library is itself implemented as a set of packages, listed in
[Using Packages](using.md), which ship with the default `graphix` binary. The same `defpackage!` macro and `Package` trait
that power the standard library are available for third-party packages.

## Getting Started

- [Using Packages](./using.md) covers installing, removing, and managing packages
- [Creating Packages](./creating.md) covers building your own packages
- [Standalone Binaries](./standalone.md) covers building self-contained binaries from packages
