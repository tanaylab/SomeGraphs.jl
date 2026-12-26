# Bar Plots

```@meta
DocTestSetup = quote
  using SomeGraphs
  using PlotlyBase
end
```

```@docs
SomeGraphs.Bars
SomeGraphs.SomeGraphsSchema.BarsGraph
SomeGraphs.Bars.bars_graph
SomeGraphs.SomeGraphsSchema.bars_graph
SomeGraphs.SomeGraphsSchema.BarsGraphData
SomeGraphs.SomeGraphsSchema.BarsGraphConfiguration
SomeGraphs.SomeGraphsSchema.BarsConfiguration
```

**Examples:**

Default (serves as a baseline to compare with when modifying options):

```@example
using SomeGraphs
graph = bars_graph(; values = VectorValuesData(; vector = collect(0:10) .* 10))
using PlotlyDocumenter
to_documenter(graph.fig)
```

Annotations:

```@example
using SomeGraphs
graph = bars_graph(; values = VectorValuesData(; vector = collect(0:10) .* 10))
graph.data.annotations = [AnnotationData(; values = VectorValuesData(; vector = collect(0:10) .% 3, title = "score"))]
using PlotlyDocumenter
to_documenter(graph.fig)
```

```@docs
SomeGraphs.SomeGraphsSchema.SeriesBarsGraph
SomeGraphs.Bars.series_bars_graph
SomeGraphs.SomeGraphsSchema.series_bars_graph
SomeGraphs.SomeGraphsSchema.SeriesBarsGraphData
SomeGraphs.SomeGraphsSchema.SeriesData
SomeGraphs.SomeGraphsSchema.SeriesBarsGraphConfiguration
```

**Examples:**

Default (serves as a baseline to compare with when modifying options):

```@example
using SomeGraphs
graph = series_bars_graph(;
    series = [
        SeriesData(; values = VectorValuesData(; vector = collect(0:10) .* 5)),
        SeriesData(; values = VectorValuesData(; vector = collect(0:10) .^ 2)),
    ],
)
using PlotlyDocumenter
to_documenter(graph.fig)
```

Annotations:

```@example
using SomeGraphs
graph = series_bars_graph(;
    series = [
        SeriesData(; values = VectorValuesData(; vector = collect(0:10) .* 5)),
        SeriesData(; values = VectorValuesData(; vector = collect(0:10) .^ 2)),
    ],
)
graph.data.annotations = [AnnotationData(; values = VectorValuesData(; vector = collect(0:10) .% 3, title = "score"))]
using PlotlyDocumenter
to_documenter(graph.fig)
```

## Index

```@index
Pages = ["bars.md"]
```
