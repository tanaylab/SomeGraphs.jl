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

**Selecting points:**

In the rendered figure, the points may be split between several traces (e.g., one per category of colors). Each trace
holds the (1-based) index of the entity of each of its points in its `customdata`. This maps a selection in an
interactive figure back to the entities.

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
SomeGraphs.Scatters.points_density
```

**Examples:**

```@example
using SomeGraphs
graph = points_graph()
graph.data.x.vector = [
    0.2698393176826803,
    0.21199888259395777,
    -1.1403772919081927,
    0.015375662421357001,
    -1.067372097104871,
    -0.05131680407322392,
    1.1476690271171557,
    0.2619998741581797,
    -0.3294624837610639,
    0.3990906575326256,
    0.016185972979333094,
    -0.6295842065710322,
    1.74273570356108,
    -1.612316716623975,
    -1.2696818434826393,
    -2.3942962323946806,
    -0.0683194741744384,
    -0.6991502371264332,
    1.3005476302710504,
    -0.3156364801379863,
]
graph.data.y.vector = [
    -0.1764741545510277,
    0.5007984744043152,
    -1.0092288051861404,
    0.28862095432807144,
    0.3216029374844889,
    1.1177946117474804,
    0.11865114901055787,
    -2.173777902643006,
    -0.5131646448399668,
    -0.4180196978042471,
    -1.7758801658517032,
    0.5019767811414706,
    0.6519383169746722,
    1.306115558967419,
    -0.6077449865370641,
    0.6968047575410379,
    1.7053341710917538,
    -0.6584463274588279,
    0.9034430051864035,
    -0.631083973233279,
]
graph.data.points.colors.vector = points_density(; points_xs = graph.data.x.vector, points_ys = graph.data.y.vector)
graph.data.points.entities.order = sortperm(graph.data.points.colors.vector)
graph.configuration.points.colors.palette = "Viridis"
graph.configuration.points.sizes.fixed = 16
graph.configuration.figure.size.width = 200
graph.configuration.figure.size.height = 200
graph.configuration.x_axis.scale.minimum = -3
graph.configuration.y_axis.scale.minimum = -3
graph.configuration.x_axis.scale.maximum = 3
graph.configuration.y_axis.scale.maximum = 3
using PlotlyDocumenter
to_documenter(graph.fig)
```

```@docs
SomeGraphs.SomeGraphsSchema.LineGraph
SomeGraphs.Scatters.line_graph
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
