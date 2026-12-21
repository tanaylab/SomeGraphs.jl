# Heatmaps

```@meta
DocTestSetup = quote
  using SomeGraphs
  using PlotlyBase
end
```

```@docs
SomeGraphs.Heatmaps
SomeGraphs.Heatmaps.HeatmapGraph
SomeGraphs.Heatmaps.heatmap_graph
SomeGraphs.Heatmaps.HeatmapGraphData
SomeGraphs.Heatmaps.HeatmapSideData
SomeGraphs.Heatmaps.HeatmapGraphConfiguration
SomeGraphs.Heatmaps.EntriesConfiguration
SomeGraphs.Heatmaps.HeatmapSideConfiguration
SomeGraphs.Heatmaps.TicksSource
SomeGraphs.Heatmaps.TreeSource
SomeGraphs.Heatmaps.OrderSource
SomeGraphs.Heatmaps.HeatmapGraphPlacement
SomeGraphs.Heatmaps.heatmap_placement
SomeGraphs.Heatmaps.reset_placement!
SomeGraphs.Heatmaps.reuse_placement!
SomeGraphs.Heatmaps.heatmap_data_size
SomeGraphs.Heatmaps.heatmap_cell_size
SomeGraphs.Heatmaps.HeatmapLinkage
SomeGraphs.Heatmaps.HeatmapOrigin
```

**Examples:**

Default (serves as a baseline to compare with when modifying options):

```@example
using SomeGraphs
graph = heatmap_graph(;
    entries = MatrixValuesData([
        4 1 5;
        3 2 4;
        2 3 3;
        1 4 2;
    ]),
    rows = HeatmapSideData(; entities = VectorEntitiesData(; names = ["A", "B", "C", "D"])),
    columns = HeatmapSideData(; entities = VectorEntitiesData(; names = ["X", "Y", "Z"])),
)
using PlotlyDocumenter
to_documenter(graph.fig)
```

Flip axes (non-mutating):

```@example
using SomeGraphs
graph = heatmap_graph(;
    entries = MatrixValuesData([
        4 1 5;
        3 2 4;
        2 3 3;
        1 4 2;
    ]),
    rows = HeatmapSideData(; entities = VectorEntitiesData(; names = ["A", "B", "C", "D"])),
    columns = HeatmapSideData(; entities = VectorEntitiesData(; names = ["X", "Y", "Z"])),
)
flipped = flip_graph_axes(graph)
using PlotlyDocumenter
to_documenter(flipped.fig)
```

Flip axes (in-place):

```@example
using SomeGraphs
graph = heatmap_graph(;
    entries = MatrixValuesData([
        4 1 5;
        3 2 4;
        2 3 3;
        1 4 2;
    ]),
    rows = HeatmapSideData(; entities = VectorEntitiesData(; names = ["A", "B", "C", "D"])),
    columns = HeatmapSideData(; entities = VectorEntitiesData(; names = ["X", "Y", "Z"])),
)
flip_graph_axes!(graph)
using PlotlyDocumenter
to_documenter(graph.fig)
```

Annotations:

```@example
using SomeGraphs
graph = heatmap_graph(;
    entries = MatrixValuesData([
        4 1 5;
        3 2 4;
        2 3 3;
        1 4 2;
    ]),
    rows = HeatmapSideData(;
        entities = VectorEntitiesData(; names = ["A", "B", "C", "D"]),
        annotations = [AnnotationData(; values = VectorValuesData([1, 0.5, 0, 1], "score"))],
    ),
    columns = HeatmapSideData(;
        entities = VectorEntitiesData(; names = ["X", "Y", "Z"]),
        annotations = [
            AnnotationData(;
                values = VectorValuesData(["yes", "maybe", "no"], "is_special"),
                colors = ColorsConfiguration(;
                    palette = Dict("yes" => "black", "maybe" => "darkgray", "no" => "lightgray"),
                ),
            ),
        ],
    ),
)
using PlotlyDocumenter
to_documenter(graph.fig)
```

Dendograms:

```@example
using SomeGraphs
graph = heatmap_graph(;
    entries = MatrixValuesData([
        4 1 5;
        3 2 4;
        2 3 3;
        1 4 2;
    ]),
    rows = HeatmapSideData(;
        entities = VectorEntitiesData(; names = ["A", "B", "C", "D"]),
        annotations = [AnnotationData(; values = VectorValuesData([1, 0.5, 0, 1], "score"))],
    ),
    columns = HeatmapSideData(;
        entities = VectorEntitiesData(; names = ["X", "Y", "Z"]),
        annotations = [
            AnnotationData(;
                values = VectorValuesData(["yes", "maybe", "no"], "is_special"),
                colors = ColorsConfiguration(;
                    palette = Dict("yes" => "black", "maybe" => "darkgray", "no" => "lightgray"),
                ),
            ),
        ],
    ),
)
graph.configuration.rows.dendogram_size = 80
graph.configuration.columns.dendogram_size = 80
using PlotlyDocumenter
to_documenter(graph.fig)
```

Gaps:

```@example
using SomeGraphs
graph = heatmap_graph(;
    entries = MatrixValuesData([
        4 1 5;
        3 2 4;
        2 3 3;
        1 4 2;
    ]),
    rows = HeatmapSideData(;
        entities = VectorEntitiesData(; names = ["A", "B", "C", "D"]),
        annotations = [AnnotationData(; values = VectorValuesData([1, 0.5, 0, 1], "score"))],
        arrangement = ArrangementData(; groups = VectorValuesData([1, 1, 2, 2])),
    ),
    columns = HeatmapSideData(;
        entities = VectorEntitiesData(; names = ["X", "Y", "Z"]),
        annotations = [
            AnnotationData(;
                values = VectorValuesData(["yes", "maybe", "no"], "is_special"),
                colors = ColorsConfiguration(;
                    palette = Dict("yes" => "black", "maybe" => "darkgray", "no" => "lightgray"),
                ),
            ),
        ],
        arrangement = ArrangementData(; groups = VectorValuesData(["L", "M", "M"])),
    ),
)
graph.configuration.rows.dendogram_size = 80
graph.configuration.columns.dendogram_size = 80
using PlotlyDocumenter
to_documenter(graph.fig)
```

Subgroups (a 2nd level of grouping nested in the groups). The groups are numbered, so they are shown in the order of
their numbers; the subgroups are named, so they are placed by the clustering, but each of them is still contiguous
inside its group:

```@example
using SomeGraphs
graph = heatmap_graph(;
    entries = MatrixValuesData([
        4 1 5 2 4 1;
        3 2 4 3 3 2;
        2 3 3 4 2 3;
        1 4 2 5 1 4;
    ]),
    rows = HeatmapSideData(; entities = VectorEntitiesData(; names = ["A", "B", "C", "D"])),
    columns = HeatmapSideData(;
        entities = VectorEntitiesData(; names = ["U", "V", "W", "X", "Y", "Z"]),
        arrangement = ArrangementData(;
            groups = VectorValuesData([1, 1, 1, 2, 2, 2]),
            subgroups = VectorValuesData(["P", "Q", "P", "R", "R", "S"]),
        ),
    ),
)
graph.configuration.columns.order_source = GruvaeusWainerTreeReorder
graph.configuration.columns.subgroups_gap = 1
using PlotlyDocumenter
to_documenter(graph.fig)
```

Label the groups of the columns instead of their names. The names are still shown in the hovers:

```@example
using SomeGraphs
graph = heatmap_graph(;
    entries = MatrixValuesData([
        4 1 5 2 4 1;
        3 2 4 3 3 2;
        2 3 3 4 2 3;
        1 4 2 5 1 4;
    ]),
    rows = HeatmapSideData(; entities = VectorEntitiesData(; names = ["A", "B", "C", "D"])),
    columns = HeatmapSideData(;
        entities = VectorEntitiesData(; names = ["U", "V", "W", "X", "Y", "Z"]),
        arrangement = ArrangementData(; groups = VectorValuesData(["L", "L", "L", "M", "M", "N"])),
    ),
)
graph.configuration.columns.ticks_source = GroupsTicks
using PlotlyDocumenter
to_documenter(graph.fig)
```

Hide some rows. The hidden ones are still part of the data, so they still count in the colors scale (unless
`include_hidden` is disabled in the `scale` of the `entries.colors`):

```@example
using SomeGraphs
graph = heatmap_graph(;
    entries = MatrixValuesData([
        4 1 5;
        3 2 4;
        2 3 3;
        1 4 2;
    ]),
    rows = HeatmapSideData(;
        entities = VectorEntitiesData(; names = ["A", "B", "C", "D"], mask = [true, false, true, true]),
    ),
    columns = HeatmapSideData(; entities = VectorEntitiesData(; names = ["X", "Y", "Z"])),
)
using PlotlyDocumenter
to_documenter(graph.fig)
```

## Index

```@index
Pages = ["heatmaps.md"]
```
