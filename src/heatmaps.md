# Heatmaps

```@meta
DocTestSetup = quote
  using SomeGraphs
  using PlotlyBase
end
```

```@docs
SomeGraphs.Heatmaps
SomeGraphs.SomeGraphsSchema.HeatmapGraph
SomeGraphs.Heatmaps.heatmap_graph
SomeGraphs.SomeGraphsSchema.heatmap_graph
SomeGraphs.SomeGraphsSchema.HeatmapGraphData
SomeGraphs.SomeGraphsSchema.HeatmapSideData
SomeGraphs.SomeGraphsSchema.HeatmapGraphConfiguration
SomeGraphs.SomeGraphsSchema.EntriesConfiguration
SomeGraphs.SomeGraphsSchema.HeatmapSideConfiguration
SomeGraphs.SomeGraphsSchema.TicksSource
SomeGraphs.SomeGraphsSchema.TreeSource
SomeGraphs.SomeGraphsSchema.OrderSource
SomeGraphs.SomeGraphsSchema.HeatmapGraphPlacement
SomeGraphs.Heatmaps.graph_placement
SomeGraphs.Heatmaps.reset_placement!
SomeGraphs.Heatmaps.reuse_placement!
SomeGraphs.Heatmaps.heatmap_data_size
SomeGraphs.Heatmaps.heatmap_cell_size
SomeGraphs.SomeGraphsSchema.HeatmapLinkage
SomeGraphs.SomeGraphsSchema.HeatmapMetric
SomeGraphs.SomeGraphsSchema.HeatmapOrigin
```

!!! note

    Nothing detects that the cached placement went stale. Call [`reset_placement!`](@ref) after changing anything it
    was computed from (see the table in [`HeatmapSideConfiguration`](@ref)). The groups are easy to forget. They
    constrain the clustering, so saving the same graph twice, grouped differently each time, reuses the placement of
    the first grouping, unless the cache is reset in between.

**Examples:**

Default (serves as a baseline to compare with when modifying options):

```@example
using SomeGraphs
graph = heatmap_graph(;
    entries = MatrixValuesData(; matrix = [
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
    entries = MatrixValuesData(; matrix = [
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
    entries = MatrixValuesData(; matrix = [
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
    entries = MatrixValuesData(; matrix = [
        4 1 5;
        3 2 4;
        2 3 3;
        1 4 2;
    ]),
    rows = HeatmapSideData(;
        entities = VectorEntitiesData(; names = ["A", "B", "C", "D"]),
        annotations = [AnnotationData(; values = VectorValuesData(; vector = [1, 0.5, 0, 1], title = "score"))],
    ),
    columns = HeatmapSideData(;
        entities = VectorEntitiesData(; names = ["X", "Y", "Z"]),
        annotations = [
            AnnotationData(;
                values = VectorValuesData(; vector = ["yes", "maybe", "no"], title = "is_special"),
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
    entries = MatrixValuesData(; matrix = [
        4 1 5;
        3 2 4;
        2 3 3;
        1 4 2;
    ]),
    rows = HeatmapSideData(;
        entities = VectorEntitiesData(; names = ["A", "B", "C", "D"]),
        annotations = [AnnotationData(; values = VectorValuesData(; vector = [1, 0.5, 0, 1], title = "score"))],
    ),
    columns = HeatmapSideData(;
        entities = VectorEntitiesData(; names = ["X", "Y", "Z"]),
        annotations = [
            AnnotationData(;
                values = VectorValuesData(; vector = ["yes", "maybe", "no"], title = "is_special"),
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
    entries = MatrixValuesData(; matrix = [
        4 1 5;
        3 2 4;
        2 3 3;
        1 4 2;
    ]),
    rows = HeatmapSideData(;
        entities = VectorEntitiesData(; names = ["A", "B", "C", "D"]),
        annotations = [AnnotationData(; values = VectorValuesData(; vector = [1, 0.5, 0, 1], title = "score"))],
        arrangement = ArrangementData(; groups = VectorValuesData(; vector = [1, 1, 2, 2])),
    ),
    columns = HeatmapSideData(;
        entities = VectorEntitiesData(; names = ["X", "Y", "Z"]),
        annotations = [
            AnnotationData(;
                values = VectorValuesData(; vector = ["yes", "maybe", "no"], title = "is_special"),
                colors = ColorsConfiguration(;
                    palette = Dict("yes" => "black", "maybe" => "darkgray", "no" => "lightgray"),
                ),
            ),
        ],
        arrangement = ArrangementData(; groups = VectorValuesData(; vector = ["L", "M", "M"])),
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
    entries = MatrixValuesData(; matrix = [
        4 1 5 2 4 1;
        3 2 4 3 3 2;
        2 3 3 4 2 3;
        1 4 2 5 1 4;
    ]),
    rows = HeatmapSideData(; entities = VectorEntitiesData(; names = ["A", "B", "C", "D"])),
    columns = HeatmapSideData(;
        entities = VectorEntitiesData(; names = ["U", "V", "W", "X", "Y", "Z"]),
        arrangement = ArrangementData(;
            groups = VectorValuesData(; vector = [1, 1, 1, 2, 2, 2]),
            subgroups = VectorValuesData(; vector = ["P", "Q", "P", "R", "R", "S"]),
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
    entries = MatrixValuesData(; matrix = [
        4 1 5 2 4 1;
        3 2 4 3 3 2;
        2 3 3 4 2 3;
        1 4 2 5 1 4;
    ]),
    rows = HeatmapSideData(; entities = VectorEntitiesData(; names = ["A", "B", "C", "D"])),
    columns = HeatmapSideData(;
        entities = VectorEntitiesData(; names = ["U", "V", "W", "X", "Y", "Z"]),
        arrangement = ArrangementData(; groups = VectorValuesData(; vector = ["L", "L", "L", "M", "M", "N"])),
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
    entries = MatrixValuesData(; matrix = [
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
