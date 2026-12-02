# The Block Widget

The `block` widget is a container that wraps other widgets with optional borders, titles, and styling. It's one of the most commonly used widgets for creating structured layouts and visually separating different sections of your TUI.

## Interface

```graphix
{{#include ../../../../stdlib/graphix-package-tui/src/graphix/block.gxi}}
```

## Parameters

- **border** - Which sides have a border: `` `All ``, `` `None ``, or an array of sides, e.g. `` &[`Top, `Left] `` (one side alone is still an array, `` &[`Top] ``)
- **border_style** - Style for the border
- **merge_borders** - Strategy for merging borders of adjacent blocks: `Replace`, `Exact`, or `Fuzzy`
- **title** - Line displayed at the top of the block
- **title_bottom** - Line displayed at the bottom of the block
- **style** - Style for the block's interior
- **size** (output) - Inner area the child is drawn in (inside borders and padding); pass `&mut size` where `size: tui::Size`

## Examples

### Basic Usage

```graphix
{{#include ../../examples/tui/block_basic.gx}}
```

![Basic Block](./media/block_basic.png)

### Focus Indication

Use dynamic styling to show which block has focus; Tab moves it:

```graphix
{{#include ../../examples/tui/block_focus.gx}}
```

<!-- CR claude for eric: [doc-drift/low] Five TUI screenshots show older versions of
their examples. This one has a single "Block 1 / Content here" block, but block_focus.gx
now draws two panes that Tab switches. scroll.md's scroll_list.png shows five
unhighlighted items (the example has 30, with the selection highlighted). paragraph.md's
paragraph_scrollable.gif shows one wrapped paragraph (now 60 numbered lines).
scroll.md's scroll_paragraph.gif shows "Very long text content..." (now 100 numbered
lines). paragraph_log_viewer.gif shows a real syslog line from the author's host (the
example now publishes a simulated log). Re-capture the five and drop the syslog image.
Found by comparing each image with the example run in a terminal. (examples-tui-05) -->
<!-- 2026-12-02 claude: Readdressed to eric: These TUI screenshots/GIFs (overlaps
book-ui-a-02, which adds scroll_basic.png) are X11 desktop window captures of an xterm
and cannot be faithfully recreated headlessly (vhs/agg are not installed and synthetic
renders would not match the rest of book/src/ui/tui/media/). Options: (1) Eric
re-captures the 6 images from the current examples on his desktop (replacing the host
syslog gif); (2) remove the 6 stale images and links until re-captured or switch TUI
media to an automated terminal capture tool. Recommendation: (1). -->
![Styled Block](./media/block_focus.png)

### Dynamic Titles

Titles can contain reactive values that update automatically:

```graphix
{{#include ../../examples/tui/block_dynamic_title.gx}}
```

![Block With Dynamic Title](./media/block_dynamic_title.png)

## See Also

- [layout](layout.md) - For arranging multiple blocks
- [paragraph](paragraph.md) - Common content for blocks
- [text](text.md) - For creating styled text content
