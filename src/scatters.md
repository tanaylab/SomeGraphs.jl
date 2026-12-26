# Scatter Plots

```@meta
DocTestSetup = quote
  using SomeGraphs
  using PlotlyBase
end
```

```@docs
SomeGraphs.Scatters
SomeGraphs.SomeGraphsSchema.PointsGraph
SomeGraphs.Scatters.points_graph
SomeGraphs.SomeGraphsSchema.points_graph
SomeGraphs.SomeGraphsSchema.PointsGraphData
SomeGraphs.SomeGraphsSchema.PointsData
SomeGraphs.SomeGraphsSchema.BordersData
SomeGraphs.SomeGraphsSchema.EdgesData
SomeGraphs.SomeGraphsSchema.Edge
SomeGraphs.SomeGraphsSchema.SelectionData
SomeGraphs.SomeGraphsSchema.Box
SomeGraphs.SomeGraphsSchema.Point
SomeGraphs.SomeGraphsSchema.PointsGraphConfiguration
SomeGraphs.SomeGraphsSchema.ScattersConfiguration
SomeGraphs.SomeGraphsSchema.LabelsConfiguration
SomeGraphs.SomeGraphsSchema.LabelDirection
```

**Examples:**

Default (serves as a baseline to compare with when modifying options):

```@example
using SomeGraphs
graph = points_graph(;
    x = VectorValuesData(; vector = collect(0:10) .* 10),
    y = VectorValuesData(; vector = collect(0:10) .^ 2),
)
using PlotlyDocumenter
to_documenter(graph.fig)
```

Flip axes (non-mutating):

```@example
using SomeGraphs
graph = points_graph(;
    x = VectorValuesData(; vector = collect(0:10) .* 10),
    y = VectorValuesData(; vector = collect(0:10) .^ 2),
)
flipped = flip_graph_axes(graph)
using PlotlyDocumenter
to_documenter(flipped.fig)
```

Flip axes (in-place):

```@example
using SomeGraphs
graph = points_graph(;
    x = VectorValuesData(; vector = collect(0:10) .* 10),
    y = VectorValuesData(; vector = collect(0:10) .^ 2),
)
flip_graph_axes!(graph)
using PlotlyDocumenter
to_documenter(graph.fig)
```

Borders:

```@example
using SomeGraphs
graph = points_graph(;
    x = VectorValuesData(; vector = collect(0:10) .* 10),
    y = VectorValuesData(; vector = collect(0:10) .^ 2),
)
graph.configuration.borders.colors.fixed = "black"
graph.configuration.borders.sizes.fixed = 1
using PlotlyDocumenter
to_documenter(graph.fig)
```

Edges:

```@example
using SomeGraphs
graph = points_graph(;
    x = VectorValuesData(; vector = collect(0:10) .* 10),
    y = VectorValuesData(; vector = collect(0:10) .^ 2),
    edges = EdgesData(; points = [(1, 8), (2, 9), (3, 10), (4, 11)]),
)
using PlotlyDocumenter
to_documenter(graph.fig)
```

Selection (box):

```@example
using SomeGraphs
graph = points_graph(;
    x = VectorValuesData(; vector = collect(0:10) .* 10),
    y = VectorValuesData(; vector = collect(0:10) .^ 2),
    selection = SelectionData(; box = (25, 75, 5, 50)),
)
using PlotlyDocumenter
to_documenter(graph.fig)
```

Selection (polygon):

```@example
using SomeGraphs
graph = points_graph(;
    x = VectorValuesData(; vector = collect(0:10) .* 10),
    y = VectorValuesData(; vector = collect(0:10) .^ 2),
    selection = SelectionData(; polygon = [(10, 0), (90, 40), (70, 90), (0, 30)]),
)
using PlotlyDocumenter
to_documenter(graph.fig)
```

Diagonal bands (linear scales):

```@example
using SomeGraphs
graph = points_graph(;
    x = VectorValuesData(; vector = collect(0:10) .* 10),
    y = VectorValuesData(; vector = collect(0:10) .^ 2),
)
graph.configuration.diagonal_bands.low.offset = -25
graph.configuration.diagonal_bands.middle.offset = 0
graph.configuration.diagonal_bands.high.offset = +25
using PlotlyDocumenter
to_documenter(graph.fig)
```

Diagonal bands (log scales):

```@example
using SomeGraphs
graph = points_graph(;
    x = VectorValuesData(; vector = collect(0:10) .* 10),
    y = VectorValuesData(; vector = collect(0:10) .^ 2),
)
graph.configuration.x_axis.scale.log_base = Log10Base
graph.configuration.y_axis.scale.log_base = Log10Base
graph.configuration.x_axis.scale.log_regularization = 1
graph.configuration.y_axis.scale.log_regularization = 1
graph.configuration.diagonal_bands.low.offset = 1 / 4
graph.configuration.diagonal_bands.middle.offset = 1
graph.configuration.diagonal_bands.high.offset = 4
using PlotlyDocumenter
to_documenter(graph.fig)
```

Labels (away from the rising diagonal):

```@example
using SomeGraphs
graph = points_graph(;
    x = VectorValuesData(; vector = collect(0:10) .* 10),
    y = VectorValuesData(; vector = collect(0:10) .^ 2),
)
graph.data.points.entities.names = ["A", "B", "C", "D", "E", "F", "G", "H", "I", "J", "K"]
graph.data.points.label_directions = [
    nothing,
    nothing,
    AwayFromRisingDiagonalDirection,
    nothing,
    AwayFromRisingDiagonalDirection,
    nothing,
    nothing,
    nothing,
    AwayFromRisingDiagonalDirection,
    nothing,
    nothing,
]
using PlotlyDocumenter
to_documenter(graph.fig)
```

```@docs
SomeGraphs.SomeGraphsSchema.LineGraph
SomeGraphs.Scatters.line_graph
SomeGraphs.SomeGraphsSchema.line_graph
SomeGraphs.SomeGraphsSchema.LineGraphData
SomeGraphs.SomeGraphsSchema.LineGraphConfiguration
```

**Examples:**

Default (serves as a baseline to compare with when modifying options):

```@example
using SomeGraphs
graph = line_graph(;
    x = VectorValuesData(; vector = collect(0:10) .* 10),
    y = VectorValuesData(; vector = collect(0:10) .^ 2),
)
using PlotlyDocumenter
to_documenter(graph.fig)
```

With points:

```@example
using SomeGraphs
graph = line_graph(;
    x = VectorValuesData(; vector = collect(0:10) .* 10),
    y = VectorValuesData(; vector = collect(0:10) .^ 2),
)
graph.configuration.show_points = true
using PlotlyDocumenter
to_documenter(graph.fig)
```

Filled:

```@example
using SomeGraphs
graph = line_graph(;
    x = VectorValuesData(; vector = collect(0:10) .* 10),
    y = VectorValuesData(; vector = collect(0:10) .^ 2),
)
graph.configuration.line.is_filled = true
using PlotlyDocumenter
to_documenter(graph.fig)
```

```@docs
SomeGraphs.SomeGraphsSchema.LinesGraph
SomeGraphs.Scatters.lines_graph
SomeGraphs.SomeGraphsSchema.lines_graph
SomeGraphs.SomeGraphsSchema.LinesGraphData
SomeGraphs.SomeGraphsSchema.LineData
SomeGraphs.SomeGraphsSchema.LinesGraphConfiguration
```

**Examples:**

Default (serves as a baseline to compare with when modifying options):

```@example
using SomeGraphs
graph = lines_graph(;
    lines = [
        LineData(;
            x = VectorValuesData(; vector = collect(0:10) .* 10),
            y = VectorValuesData(; vector = collect(0:10) .^ 2),
        ),
        LineData(; x = VectorValuesData(; vector = [0, 90]), y = VectorValuesData(; vector = [50, 0])),
    ],
)
using PlotlyDocumenter
to_documenter(graph.fig)
```

Filled:

```@example
using SomeGraphs
graph = lines_graph(;
    lines = [
        LineData(;
            x = VectorValuesData(; vector = collect(0:10) .* 10),
            y = VectorValuesData(; vector = collect(0:10) .^ 2),
        ),
        LineData(; x = VectorValuesData(; vector = [0, 90]), y = VectorValuesData(; vector = [50, 0])),
    ],
)
graph.configuration.line.is_filled = true
using PlotlyDocumenter
to_documenter(graph.fig)
```

Stacked:

```@example
using SomeGraphs
graph = lines_graph(;
    lines = [
        LineData(;
            x = VectorValuesData(; vector = collect(0:10) .* 10),
            y = VectorValuesData(; vector = collect(0:10) .^ 2),
        ),
        LineData(; x = VectorValuesData(; vector = [0, 90]), y = VectorValuesData(; vector = [50, 0])),
    ],
)
graph.configuration.line.is_filled = true
graph.configuration.stacking = StackValues
using PlotlyDocumenter
to_documenter(graph.fig)
```

Fractions:

```@example
using SomeGraphs
graph = lines_graph(;
    lines = [
        LineData(;
            x = VectorValuesData(; vector = collect(0:10) .* 10),
            y = VectorValuesData(; vector = collect(0:10) .^ 2),
        ),
        LineData(; x = VectorValuesData(; vector = [0, 90]), y = VectorValuesData(; vector = [50, 0])),
    ],
)
graph.configuration.line.is_filled = true
graph.configuration.stacking = StackFractions
using PlotlyDocumenter
to_documenter(graph.fig)
```

Percents:

```@example
using SomeGraphs
graph = lines_graph(;
    lines = [
        LineData(;
            x = VectorValuesData(; vector = collect(0:10) .* 10),
            y = VectorValuesData(; vector = collect(0:10) .^ 2),
        ),
        LineData(; x = VectorValuesData(; vector = [0, 90]), y = VectorValuesData(; vector = [50, 0])),
    ],
)
graph.configuration.line.is_filled = true
graph.configuration.stacking = StackFractions
graph.configuration.y_axis.scale.percent = true
using PlotlyDocumenter
to_documenter(graph.fig)
```

## Index

```@index
Pages = ["scatters.md"]
```
