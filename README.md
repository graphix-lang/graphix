<p align="center">
  <img src="docs/graphix-logo-full.svg" alt="Graphix" height="72">
</p>

Graphix is a statically-typed functional programming language that compiles to
reactive dataflow graphs. Unlike React or Vue where reactivity is a library
bolted onto the language, Graphix is reactive at the language level — every
expression is a node in a live graph, and changes propagate through
automatically.

It feels familiar to anyone who knows Haskell, OCaml, or F#: lexically scoped,
expression-oriented, with structural and nominal abstract types, traits,
algebraic data types, pattern matching, parametric polymorphism, first-class
functions, and structured reactivity (`seq`/`seqq`, `on`, `fresh`). Pure
expression graphs and collection loops JIT-compile to native code via Cranelift
with automatic parallel evaluation, and the toolchain ships with an interactive
REPL, live debugger, canonical formatter (`graphix fmt`), LSP (`graphix lsp`),
TUI and GUI frameworks, and [netidx](https://netidx.github.io/netidx-book)
networking.

```rust
use tui::{line, style, block::block, text::text};

let counter = count(sys::time::timer(duration:1.s, true));

let content = text(&"Counter: [counter]");

block(
  #border: &`All,
  #title: &line("My First TUI"),
  #style: &style(#fg: `Green),
  &content
)
```
![tui](book/src/ui/tui/media/overview_first.gif)

## Install

```bash
cargo install graphix-shell
```

Building from source requires Rust, `clang`, OpenSSL, Kerberos, and
`pkg-config` / `pkgconf` development packages (see the
[installation guide](https://graphix-lang.github.io/graphix/book/install.html)
for Linux and macOS package commands).

Tagged releases also publish prebuilt `graphix` binaries on GitHub Releases.
These archives are intended to make Graphix installable by tools such as
`mise` without requiring every user to build from source.

## Learn More

**[graphix-lang.github.io/graphix](https://graphix-lang.github.io/graphix)**

[Documentation](https://graphix-lang.github.io/graphix/book/) ·
[Discord](https://discord.gg/bQv4gNR8WK) ·
[GitHub](https://github.com/graphix-lang/graphix)

## License

MIT
