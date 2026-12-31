# The Scrollbar Widget

The `scrollbar` widget adds a visual scrollbar indicator to scrollable content, making it clear when content extends beyond the visible area and showing the current scroll position.

## Interface

```graphix
{{#include ../../../../stdlib/graphix-package-tui/src/graphix/scrollbar.gxi}}
```

## Parameters

- **orientation** - Where the scrollbar sits: `` `VerticalRight `` (default), `` `VerticalLeft ``, `` `HorizontalBottom ``, or `` `HorizontalTop ``
- **position** - Current scroll position, typically the Y offset (default: 0)
- **content_length** - The number of scroll positions in the content; nothing measures the child, so a scrollbar without one draws no bar (default: 0)
- **viewport_length** - How many positions the view shows at once, which sizes the thumb (default: the bar's own length)
- **begin_symbol**, **end_symbol** - The arrows at each end; null, the default, draws none
- **track_symbol** - The track the thumb runs along; null, the default, draws none
- **thumb_symbol** - The thumb; null, the default, keeps ratatui's own
- **style**, **begin_style**, **end_style**, **thumb_style**, **track_style** - Optional styles for the scrollbar and each of its parts
- **size** (output) - Inner area left for the child after the scrollbar's row or column; pass `&mut size` where `size: tui::Size`
- **child** (positional `&Tui`) - The scrollable child widget

## Examples

### Basic Usage

```graphix
{{#include ../../examples/tui/scroll_basic.gx}}
```

<!-- CR claude for eric: [doc-drift/low] Six TUI screenshots show programs their
examples no longer are. scroll_basic.png shows one wrapped sentence for 50 'Line N'
rows; scroll_paragraph.gif shows 'Very long text content...' for 100 lines;
scroll_list.png shows 5 items for 30. paragraph_scrollable.gif (paragraph.md) shows a
wrapped sentence for 60 numbered lines; paragraph_log_viewer.gif shows a syslog line for
the simulated entries; block_focus.png (block.md) shows one block where the example
draws two panes that Tab moves between. Re-capture them from the current examples. Found
by reading; not run. (book-ui-a-02) -->
<!-- 2026-12-02 claude: Readdressed to eric: These 6 TUI screenshots/GIFs are X11
desktop window captures of an xterm and cannot be faithfully recreated headlessly
(vhs/agg are not installed and synthetic renders would not match the rest of
book/src/ui/tui/media/). Options: (1) Eric re-captures all 6 from the current examples
on his desktop (replacing the host syslog gif); (2) remove the 6 stale images and links
until re-captured or switch TUI media to an automated terminal capture tool.
Recommendation: (1). -->
<!-- 2026-12-02 claude: Eric ruled (2026-12-02, D85 Q24.4a): keep `for eric` for desktop
recapture of the 6 TUI screenshots/GIFs. -->
![Basic Scrollbar](./media/scroll_basic.png)

### Scrollable Paragraph

```graphix
{{#include ../../examples/tui/scroll_paragraph.gx}}
```

![Scrollable Paragraph](./media/scroll_paragraph.gif)

### Scrollable List

```graphix
{{#include ../../examples/tui/scroll_list.gx}}
```

![Scrollable List](./media/scroll_list.png)


## See Also

- [paragraph](paragraph.md) - For scrollable text content
- [list](list.md) - For scrollable lists
- [table](table.md) - For scrollable tables
- [block](block.md) - For containing scrollable content
