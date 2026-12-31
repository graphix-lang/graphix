# Line Edit

`tui::line_edit` provides a single-line text editor for TUI applications:
printable characters and pasted text insert at the cursor, `Backspace` and
`Delete` remove characters, and `Left`, `Right`, `Home`, and `End` move
the cursor.

## Interface

```graphix
{{#include ../../../../stdlib/graphix-package-tui/src/graphix/line_edit.gxi}}
```

## Functions

- **`state(initial)`** - Create a fresh `State` (`{ value: string, cursor: i64 }`) holding `initial` with the cursor at the end
- **`step(st, e)`** - Pure transition: returns the next `State` for a consumed terminal event, or `null` for an event the editor ignores (including Ctrl/Alt chords)
- **`handle(st, e)`** - Mutating wrapper over `step` taking `st: &mut State` (works with place references such as `&mut editors[i]`); returns `` `Stop `` when consumed and `` `Continue `` otherwise
- **`view(?#mask, ?#style, ?#focused, st)`** - Render `&State` as a `Line`: `#mask` replaces each character (for passwords/secrets), `#style` applies a base style, and `#focused` (default `true`) highlights the cursor cell in reverse video

## Example

```graphix
{{#include ../../examples/tui/input_line_edit.gx}}
```

## See Also

- [Form](form.md) - Multi-field modal forms built on `line_edit`
- [Input Handling](input.md) - Routing terminal events with `input_handler`
