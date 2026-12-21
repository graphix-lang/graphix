# Input Handling

The input handling system allows TUI applications to respond to keyboard, mouse,
and other terminal events. Input handlers wrap widgets and intercept events
before they propagate further.

## The Event Type

All terminal events are represented by the `Event` type:

```graphix
{{#include ../../../../stdlib/graphix-package-tui/src/graphix/input_handler.gxi:event}}
```

- `FocusGained` / `FocusLost`: Terminal window focus changes (enabled while the display runs, independently of mouse input)
- `Key`: Keyboard input
- `Mouse`: Mouse input (requires `*tui::mouse <- true`)
- `Paste`: Bracketed paste content
- `Resize`: Terminal was resized to (columns, rows)

## Keyboard Events

Keyboard events contain detailed information about key presses:

```graphix
{{#include ../../../../stdlib/graphix-package-tui/src/graphix/input_handler.gxi:key_event}}
{{#include ../../../../stdlib/graphix-package-tui/src/graphix/input_handler.gxi:key_event_state}}
```

### Key Codes

```graphix
{{#include ../../../../stdlib/graphix-package-tui/src/graphix/input_handler.gxi:key_code}}
{{#include ../../../../stdlib/graphix-package-tui/src/graphix/input_handler.gxi:key_code_parts}}
```

Character keys use `Char(string)`, e.g., `Char("a")` or `Char("A")`.
Function keys use `F(i64)`, e.g., `F(1)` for F1.

### Key Event Kind

```graphix
{{#include ../../../../stdlib/graphix-package-tui/src/graphix/input_handler.gxi:key_event_kind}}
```

Most applications only care about `Press` events, and must say so: a
terminal that reports releases (the Windows console does) delivers two
events per keystroke, and a handler that matches `` `Key(k) `` alone
runs twice. `on_press(e, f)` calls `f` with the `KeyEvent` when `e` is a
press and continues on everything else. It returns what a handler
returns, so it is usually the handler's whole body:

```graphix,fragment
let handle = |e: Event| on_press(e, |k| on k {
  select k.code {
    `Up => { sel <- max(0, sel - 1); `Stop },
    `Down => { sel <- sel + 1; `Stop },
    _ => `Continue
  }
});
input_handler(#handle: &handle, &view)
```

The [`on k` block](../../core/on.md) clocks the handler to the key: each
arm reads `sel` as it is at the key and writes once.

A handler that wants mouse, paste, resize or a release selects on the
`Event` itself. A modal one that lets nothing through wraps the call
and answers every event by sampling the answer on the event (a bare
constant never fires, so it answers no event: an unanswered event stops
at this handler anyway, so `e ~` is explicit for `` `Stop `` and
essential for `` `Continue ``):

```graphix,fragment
let modal = |e: Event| { on_press(e, keys); e ~ `Stop };
```

### Key Modifiers

```graphix
{{#include ../../../../stdlib/graphix-package-tui/src/graphix/input_handler.gxi:key_modifier}}
```

The `modifiers` array contains all modifiers held during the key event.

## Ending the Program

A TUI program runs until Ctrl-C (or the interrupt, `Ctrl-\`), or until it
calls `tui::exit`, which ends it the same way: the terminal is restored
and the runtime stops. Neither key reaches the program. Shown in the
REPL, Ctrl-C leaves the display with the session kept, and `Ctrl-\` also
replaces the runtime with a fresh one.
Fire it from the key that quits. In a handler clocked by `on k`:

```graphix,ignore
`Char("q") => { tui::exit(null); `Stop }
```

By hand it is sampled with the event, `tui::exit(k ~ null)`.

## Handing the Terminal to a Program

Some steps belong on the plain terminal — a `sudo` password prompt, an
editor. `tui::suspend` takes a level: while its input is true the
display has released the terminal (leaving the alternate screen and
raw mode, and dropping its input reader), and when the input goes
false the display takes it back with a full repaint. Its result is the
display's actual state, so start the program on the release and clear
the level with the program's exit:

```graphix,fragment
let mut suspended = false;
{
  catch(e) { println("could not run: [e]"); suspended <- e ~ false };
  suspended <- kk ~ true;
  let released = tui::suspend(suspended)?;
  let go = select released { true => released, false => never() };
  let child = sys::process::spawn(sys::process::options(#args: ["-v"], go ~ "sudo"))?;
  let status = sys::process::wait(child.proc)?;
  suspended <- status ~ false
}
```

## Mouse Events

Mouse events require enabling mouse support first:

```graphix
*tui::mouse <- true
```

Mouse events contain position and action information:

```graphix
{{#include ../../../../stdlib/graphix-package-tui/src/graphix/input_handler.gxi:mouse}}
```

## Creating Input Handlers

Use `tui::input_handler::input_handler` to wrap a widget with event handling:

```graphix
{{#include ../../../../stdlib/graphix-package-tui/src/graphix/input_handler.gxi:handler}}
```

The handler function receives events and returns:
- `Stop`: The event was handled; don't propagate to other handlers
- `Continue`: Pass the event to the next handler

The handler may not raise an error: it is called from the display,
outside any `catch`, so handle errors in its body (`$`, or a `catch`
inside it). `on_press` is the usual body, and it may throw what its
callback throws.

### Basic Example

```graphix
{{#include ../../examples/tui/input_basic.gx}}
```

The handler is an `on k` block, so its arms write `count <- count + 1`
as it reads: every read is the value at the key, and a constant such as
`` mode <- `Insert `` acts once a key. Outside such a block a write
inside a select arm fires when its right-hand side fires, and entering
an arm is not an event. So `count <- count + 1` would write nothing at
the key press, and once `count` changed while its arm was still selected
it would fire again on its own update and loop; a constant would never
fire (the check warns of it). By hand, each arm samples the event that
selects it, `` k@ `Char("i") => mode <- k ~ `Insert ``; the select
chapter's "Writing From an Arm" spells out why.

### Conditional Handling

The `#enabled` parameter turns a handler on and off. A disabled handler
steps aside: what it wraps, nested handlers included, gets every event
as though it were not there. Here the editing keys are a layer that is
present only while editing:

```graphix
{{#include ../../examples/tui/input_conditional.gx}}
```

## Event Propagation

Input handlers form a stack. Events flow from the outermost handler inward:

```graphix
{{#include ../../examples/tui/input_propagation.gx}}
```

If the outer handler returns `Continue`, the event reaches the inner one. If
either returns `Stop`, propagation stops.

Containers route an event to one child: a block passes it to its child,
a layout only to its `#focused` child (the first when `#focused` is not
set), tabs only to the selected tab, and an overlay only to its top
layer. A handler in a pane that is not focused, or in a tab that is not
selected, sees no event at all.

## The Raw Event Stream

For advanced use cases, you can access the raw event stream directly via
`tui::event`:

```graphix
{{#include ../../examples/tui/input_raw.gx}}
```

However, using `input_handler` is preferred as it integrates properly with the
widget tree and supports the enable/disable pattern.

## Text Entry

`tui::line_edit` is a single-line editor: `line_edit::state(initial)`
makes its state, `line_edit::handle(&mut st, e)` applies a key (typing,
paste, Backspace, Delete, Left, Right, Home, End) and answers `Stop` or
`Continue` like a handler, and `line_edit::view(&st)` renders it as a
`Line` with the cursor shown (`#mask` hides a secret):

```graphix
{{#include ../../examples/tui/input_line_edit.gx}}
```

`tui::form::form` is a modal form of several line editors: Tab and Down
move to the next field, BackTab and Up to the previous, Enter calls
`#on_submit` with every field's text, Esc calls `#on_cancel`. Render its
`view` in an `input_handler` running its `handle`, on an overlay layer.
`#style` fills its box, and `#title_style`, `#hint_style` (help, labels,
legend) and `#field_style` (each field's row) style the rest. The form is
a [fresh block](../../core/fresh.md) over its fields, so it starts over
each time they are delivered: pass them sampled on the event that opens
the form, as here, and it opens blank with the first field focused:

```graphix
{{#include ../../examples/tui/input_form.gx}}
```

## Common Patterns

### Vim-style Mode Switching

```graphix
{{#include ../../examples/tui/input_vim.gx}}
```

### Focus Management

```graphix
{{#include ../../examples/tui/input_focus.gx}}
```

## See Also

- [style](style.md) - Styling text and widgets
- [layout](layout.md) - Arranging widgets with focus support
