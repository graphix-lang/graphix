# Form

`tui::form` builds a modal multi-field form out of [`line_edit`](line_edit.md)
widgets. `Tab`/`Down` advance to the next field, `BackTab`/`Up` move to
the previous, `Enter` calls `#on_submit` with every field's text in order,
and `Esc` calls `#on_cancel`.

## Interface

```graphix
{{#include ../../../../stdlib/graphix-package-tui/src/graphix/form.gxi}}
```

## Parameters

- **`#title`** (required) - Box title string
- **`#on_submit`** (required) - Callback invoked with `Array<string>` when `Enter` is pressed
- **`#on_cancel`** - Optional callback invoked on `Esc`
- **`#help`** - Optional help text rendered above the fields
- **`#hint`** - Optional bottom title (defaults to the key legend)
- **`#style`**, **`#title_style`**, **`#hint_style`**, **`#field_style`** - Styles for the form box, title, help/labels/legend (dark gray by default), and each field row
- **`fields`** (positional) - `Array<Field>` (`{ label: string, value: string }`). The form is a [`fresh`](../../core/fresh.md) block over `fields`, so delivering `fields` sampled on the event that opens the form resets focus and field contents each time

Render `form.view` inside an `input_handler(#handle: &form.handle, ...)` on
an [`overlay`](overlay.md) layer.

## Example

```graphix
{{#include ../../examples/tui/input_form.gx}}
```

## See Also

- [Line Edit](line_edit.md) - Single-line text editor used by each field
- [Overlay](overlay.md) - Modal layers for displaying forms
- [Input Handling](input.md) - Routing events through `input_handler`
