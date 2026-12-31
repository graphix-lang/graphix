# The Bar Chart Widget

The `bar_chart` widget displays categorical data as bars, vertical by default (`` #direction: &`Horizontal `` lays them out sideways), supporting grouped bars, custom styling, and dynamic updates. It's ideal for comparing values across categories, showing rankings, or displaying resource usage.

## Interface

```graphix
{{#include ../../../../stdlib/graphix-package-tui/src/graphix/barchart.gxi}}
```

## Parameters

### bar_chart
- **max** - Maximum value for chart scale (auto-scales if not specified)
- **bar_width** - Width of each bar in characters
- **bar_gap** - Space between bars within a group
- **group_gap** - Space between bar groups
- **style** - Base style for the chart
- **direction** - `` `Vertical `` (the default) or `` `Horizontal ``
- **bar_style** - Default style for every bar
- **label_style** - Style for the bar and group labels
- **value_style** - Default style for the values drawn on the bars
- **data** (positional `&Array<BarGroup>`) - Groups of bars to render

### bar_group
- **label** - Line labeling the group (displayed below bars)
- **bars** (positional `Array<Bar>`) - Bars in this group (plain array, not `&`)

### bar
- **style** - Style for the bar
- **label** - Line labeling the bar
- **text_value** - String displayed above the bar (defaults to the numeric value)
- **value_style** - Style for this bar's value
- **value** (positional `&i64`) - Numeric bar height

## Examples

### Basic Usage

```graphix
{{#include ../../examples/tui/barchart_basic.gx}}
```

![Basic Bar Chart](./media/barchart_basic.png)

### Grouped Bars with Dynamic Data

```graphix
{{#include ../../examples/tui/barchart_grouped.gx}}
```

![Grouped Bar Chart](./media/barchart_grouped.png)

### Color-coded Values

```graphix
{{#include ../../examples/tui/barchart_colored.gx}}
```

![Colored Bar Chart](./media/barchart_colored.png)

## See Also

- [chart](chart.md) - For continuous data visualization
- [sparkline](sparkline.md) - For compact trend display
- [gauge](gauge.md) - For single value display
