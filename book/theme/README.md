# Graphix Syntax Highlighting for mdbook

This directory contains the custom syntax highlighting definition for the Graphix programming language.

## File: graphix-highlight.js

A highlight.js language definition that provides syntax highlighting for Graphix code blocks in the documentation.

### Supported Features

See `KEYWORDS` and `TYPES` in `graphix-highlight.js` for the full keyword
and type-name lists. The definition highlights:

- **Keywords and type names**: `KEYWORDS` (parser keywords plus module,
  seq, trait, and signature contextual words) and `TYPES` (primitives,
  built-in container/core aliases, and type-variable bounds).
- **Literals**: `true`, `false`, `null`; decimal, hex, binary, octal,
  and scientific numbers; duration values (`duration:1.5s`,
  `duration:500.ms`); interpolating (`"..[x].."`), template
  (`"""..\[x].."""`), and raw (`r".."`, `r#".."#`) strings.
- **Graphix syntax**: variants (`` `Tag ``), type parameters (`'a`),
  labeled arguments (`#label:`), attributes (`#[native]`), references
  (`&`, `&mut`), operators (`<-`, `->`, `=>`, `~`, `~!`, `?`, `$`, `..`,
  `::`, `@`, `*`, arithmetic/comparison/logical), module paths, and
  function calls (`name(`).
- **Comments**: line comments (`//`) and doc comments (`///`).

### Usage

The highlighter is automatically loaded by mdbook and applied to all
code blocks tagged with ` ```graphix `.
