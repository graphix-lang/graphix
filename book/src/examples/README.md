# Book Examples

Every program here is included by a page of the book
(`{{#include ../../examples/<dir>/<file>.gx}}`), so a change to one is a
change to the documentation.

- `tui/`: the terminal UI chapters
- `gui/`: the GUI chapters (`icon.gx` is a module the gui examples share)
- `net/`: the `sys::args` page
- `collection/`: the Collection trait chapter
- `stdlib/`: the standard library pages

## The gate

`graphix-shell/tests/shell/examples_compile.rs` (run in `cargo xtest`, or
directly with `cargo test -p graphix-shell --test shell examples_compile`)
builds every example (check, elaboration and fusion) against the full
shell environment, as `graphix --expand` does, so an example must build,
not only parse: a `#[native]` in one is verified there. The same test
module checks every untagged ```` ```graphix ```` fence and each `〉`
input of a REPL transcript written inline in a page; use
```` ```graphix,fragment ```` for a parsed-only snippet,
```` ```graphix,sig ```` for an interface snippet,
```` ```graphix,repl ```` for a REPL setup block,
```` ```graphix,cases ```` for `ok`/`no "..."` check lines,
```` ```graphix,ignore ```` for a schematic fragment, and
```` ```graphix,refused ```` for a program the check must refuse, with the
message a transcript after it shows. A page's REPL transcripts share one
session, and every `-:` type line must match the check, generated variable
names renamed consistently. The tui and gui packages' `examples_test`
render every UI example without a screen and drive some; any UI example
also runs by hand:

```bash
cargo run --bin graphix -- book/src/examples/tui/barchart_basic.gx
```

## Adding an example

1. Put the `.gx` file in the subdirectory of its chapter.
2. Include it in the chapter with `{{#include ../../examples/.../file.gx}}`.
3. Run it, and run `cargo test -p graphix-shell --test shell examples_compile` (or `cargo xtest`).
