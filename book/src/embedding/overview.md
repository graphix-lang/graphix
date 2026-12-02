# Embedding and Extending Graphix

There are multiple ways you can embed Graphix in your application and
extend it with Rust code.

## Packages

The recommended way to extend Graphix is by creating a
[package](../packages/overview.md). Packages let you bundle Rust built-in
functions and Graphix modules into a crate that can be installed with `graphix
package add`. The standard library itself is built as a set of packages using the
same tools available to third-party developers.

See [Packages](../packages/overview.md) for details.

## Writing Built-in Functions in Rust

A pure function of its arguments is a plain Rust function with `#[builtin]`
on it, whose parameters are the Graphix parameters by name; it runs in the
interpreter and in native code alike. An `async fn` makes a builtin that
answers later. See [Writing Built-in
Functions](../packages/creating.md#writing-built-in-functions) for examples
and how to declare, bind and register one.

See [Writing Built in Functions](./builtins.md) for the full API details.

## Custom Embedded Applications

For most standalone binaries, the simplest approach is `graphix package
build-standalone` — see [Standalone Binaries](../packages/standalone.md).

If you need more control (custom module resolvers, embedded REPLs, compiler
flags, or integration with your own Rust application), you can use the
`graphix-shell` crate directly to build a custom application. See [Custom
Embedded Applications](./shell.md) for details.

## Embedding Graphix in Your Application

Using the `graphix-compiler` crate's `rt` module (`graphix_compiler::rt`) you can embed the Graphix compiler and runtime in
your application. Then you can:

- compile and run Graphix code
- receive events from Graphix expressions
- inject events into Graphix pipelines
- call Graphix functions

The runtime uses tokio and runs on a thread of its own, driven by your tokio
runtime, so it integrates well into a normal async workflow.

See [Using Graphix as Embedded Scripting](./rt.md) for details.
