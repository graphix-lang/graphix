# Terminal User Interfaces (TUIs)

Graphix includes a comprehensive TUI library built on top of the popular Rust `ratatui` crate. This allows you to build rich, interactive terminal applications with:

### Core Components

The TUI library provides all the essential building blocks:

- **Layout**: Flexible container system with horizontal/vertical arrangement and various sizing constraints
- **Block**: Wrapper component that adds borders, titles, and styling to other components
- **Overlay**: Layered modal and popup stacking over base content
- **Scrollbar**: Visual scroll indicator beside scrollable content
- **Text**: Rich text rendering with styling, colors, and formatting
- **Paragraph**: Multi-line text with scrolling and word wrapping

### Interactive Widgets

- **Table**: Selectable data tables with custom styling
- **List**: Scrollable lists with selection and highlighting
- **Tabs**: Tabbed interface for organizing content
- **Browser**: Netidx browser component
- **Calendar**: Month calendar with highlighted dates and events
- **Line Edit & Form**: Single-line text editing ([`line_edit`](line_edit.md)) and modal forms ([`form`](form.md))

### Data Visualization

- **Chart**: Line charts with multiple datasets, custom axes, and styling
- **Bar Chart**: Grouped and individual bar charts with labels
- **Sparkline**: Compact inline charts perfect for dashboards
- **Gauge & Line Gauge**: Progress indicators and meters ([`gauge`](gauge.md), [`line_gauge`](linegauge.md))
- **Canvas**: Low-level drawing surface for custom graphics

### Terminal Globals and Input Handling

Top-level `tui` exposes the terminal size (`tui::size: Size`), the raw event
stream (`tui::event`), mouse toggle (`tui::mouse: &mut bool`), graceful exit
(`tui::exit`), and terminal suspension (`tui::suspend`).

```graphix
{{#include ../../../../stdlib/graphix-package-tui/src/graphix/mod.gxi:terminal_globals}}
```

Interactive components wrap a widget in an `input_handler` to handle
UI events that flow through the widget graph from parent to child.
Parents can choose to pass on events they receive or not. See
[Input Handling](input.md) for details.

## Building Your First TUI

Here's a simple example that demonstrates the core concepts:

```graphix
{{#include ../../examples/tui/overview_first.gx}}
```

This creates a bordered block with a counter that increments every second. The key insight is that when `counter` changes, the text automatically updates because of Graphix's reactive nature.

![First Overview](./media/overview_first.gif)

## Styling and Theming

Graphix TUIs support rich styling with:

- **Colors**: Named colors (`Red`, `Green`, `Blue`), indexed colors (`Indexed(202)`), and RGB (`Rgb({r: 255, g: 100, b: 50})`)
- **Text Effects**: Bold, dim, italic, underlined, reversed, crossed out, and the other modifiers on the [style](style.md) page
- **Background Colors**: Set background colors for any component
- **Conditional Styling**: Use `select` expressions to change styles based on state

Many widgets take optional style arguments, allowing styling to be applied at many levels.

```graphix
{{#include ../../examples/tui/overview_styling.gx}}
```

## Layout System

The layout system provides flexible component arrangement:

- **Direction**: `Horizontal` or `Vertical`
- **Constraints**: `Percentage(50)`, `Length(20)`, `Min(10)`, `Max(100)`, `Ratio(1, 3)`, `Fill(1)`
- **Flex**: how leftover space is distributed: `Legacy`, `Start`, `End`, `Center`, `SpaceBetween`, `SpaceEvenly`, `SpaceAround`
- **Focus Management**: Built-in focus handling for interactive components

```graphix
{{#include ../../examples/tui/overview_layout.gx}}
```

## State Management

In Graphix, UI state is just regular program state. Use variables to track:

- Selection states in lists and tables
- Input field contents
- Window/pane focus
- Application modes (normal, edit, command)

State changes automatically trigger UI updates:

```graphix
{{#include ../../examples/tui/overview_state.gx}}
```

## Real-time Data Integration

Graphix TUIs excel at displaying real-time data. Connect to data sources via netidx and the UI updates automatically:

```graphix
{{#include ../../examples/tui/overview_realtime.gx}}
```

## Printing While a TUI Runs

The display holds neither stdout nor stderr: whatever a program, a
library or a child process writes to either while the display runs goes
straight to where it points. On the terminal it lands over the display
and stays until the display draws over it. `print`, `println` and `log`
default to `` `Stdout ``, so redirecting stderr alone still lets a bare
`println` draw over the display; redirect stderr and write to it with
`dbg` or `` println(#dest: `Stderr, ..) `` (`graphix app.gx 2>debug.log`,
then `tail -f debug.log` in another terminal follows the program live).
Widget warnings (such as ratio clamping or ignored columns) are silenced
by the shell's default log filter and appear on stderr under
`RUST_LOG=warn` (or in the log file under `--log-dir`).
