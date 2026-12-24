# Common

```@meta
DocTestSetup = quote
  using SomeGraphs
  using PlotlyBase
end
```

```@docs
SomeGraphs.Common
SomeGraphs.Common.Graph
SomeGraphs.Common.AbstractGraphConfiguration
SomeGraphs.Common.AbstractGraphData
SomeGraphs.Common.AbstractPartData
SomeGraphs.Common.PlotlyFigure
SomeGraphs.Common.flip_graph_axes
SomeGraphs.Common.flip_graph_axes!
SomeGraphs.Common.clone_graph_sharing_data
SomeGraphs.Common.validate_graph
SomeGraphs.Common.FigureKind
SomeGraphs.Common.graph_to_figure
SomeGraphs.Common.graph_to_json
SomeGraphs.Common.graph_to_image
SomeGraphs.Common.graph_to_html
SomeGraphs.Common.SOME_GRAPHS_SCRIPT
SomeGraphs.Common.graph_to_wire
SomeGraphs.Common.compile_graph
SomeGraphs.Common.GraphFigure
SomeGraphs.Common.figure_to_json
SomeGraphs.Common.render_graph
SomeGraphs.Common.Drawing
SomeGraphs.Common.Drawings
SomeGraphs.Common.show_graph
SomeGraphs.Common.save_graph
SomeGraphs.Common.set_figure_defaults
SomeGraphs.Common.default_figure_format
SomeGraphs.Common.default_figure_directory
```

```@docs
SomeGraphs.Common.FigureConfiguration
SomeGraphs.Common.Stacking
```

**Examples:**

Default (serves as a baseline to compare with when modifying options):

```@example
using SomeGraphs
graph = distribution_graph(; distribution = DistributionData(; values = VectorValuesData([0, 0, 1, 1, 1, 3])))
using PlotlyDocumenter
to_documenter(graph.fig)
```

Reduced size:

```@example
using SomeGraphs
graph = distribution_graph(; distribution = DistributionData(; values = VectorValuesData([0, 0, 1, 1, 1, 3])))
graph.configuration.figure.size.width = 300
graph.configuration.figure.size.height = 300
using PlotlyDocumenter
to_documenter(graph.fig)
```

Change colors:

```@example
using SomeGraphs
graph = distribution_graph(; distribution = DistributionData(; values = VectorValuesData([0, 0, 1, 1, 1, 3])))
graph.configuration.figure.background_color = "lightyellow"
graph.configuration.figure.paper_color = "lightgrey"
using PlotlyDocumenter
to_documenter(graph.fig)
```

```@docs
SomeGraphs.Common.MarginsConfiguration
```

**Examples:**

Increased margins:

```@example
using SomeGraphs
graph = distribution_graph(; distribution = DistributionData(; values = VectorValuesData([0, 0, 1, 1, 1, 3])))
graph.configuration.figure.margins.left = 100
graph.configuration.figure.margins.right = 200
graph.configuration.figure.margins.top = 150
graph.configuration.figure.margins.bottom = 250
using PlotlyDocumenter
to_documenter(graph.fig)
```

```@docs
SomeGraphs.Common.FontConfiguration
```

**Examples:**

Bold tick labels and an italic axis title:

```@example
using SomeGraphs
graph = distribution_graph(; distribution = DistributionData(; values = VectorValuesData([0, 0, 1, 1, 1, 3])))
graph.configuration.value_axis.ticks_font.is_bold = true
graph.configuration.value_axis.title = "Values"
graph.configuration.value_axis.title_font.is_italic = true
using PlotlyDocumenter
to_documenter(graph.fig)
```

```@docs
SomeGraphs.Common.AxisConfiguration
SomeGraphs.Common.AxisPosition
SomeGraphs.Common.ScaleConfiguration
SomeGraphs.Common.is_specified_field
SomeGraphs.Common.is_relevant_field
```

**Examples:**

Disable ticks:

```@example
using SomeGraphs
graph = distribution_graph(; distribution = DistributionData(; values = VectorValuesData([0, 0, 1, 1, 1, 3])))
graph.configuration.value_axis.show_ticks = false
using PlotlyDocumenter
to_documenter(graph.fig)
```

Disable grid:

```@example
using SomeGraphs
graph = distribution_graph(; distribution = DistributionData(; values = VectorValuesData([0, 0, 1, 1, 1, 3])))
graph.configuration.value_axis.show_grid = false
using PlotlyDocumenter
to_documenter(graph.fig)
```

Override grid color:

```@example
using SomeGraphs
graph = distribution_graph(; distribution = DistributionData(; values = VectorValuesData([0, 0, 1, 1, 1, 3])))
graph.configuration.value_axis.grid_color = "red"
using PlotlyDocumenter
to_documenter(graph.fig)
```

Override range:

```@example
using SomeGraphs
graph = distribution_graph(; distribution = DistributionData(; values = VectorValuesData([0, 0, 1, 1, 1, 3])))
graph.configuration.value_axis.scale.minimum = 1
graph.configuration.value_axis.scale.maximum = 4
using PlotlyDocumenter
to_documenter(graph.fig)
```

Percent:

```@example
using SomeGraphs
graph = distribution_graph(; distribution = DistributionData(; values = VectorValuesData([0, 0, 1, 1, 1, 3])))
graph.configuration.value_axis.scale.percent = 1
using PlotlyDocumenter
to_documenter(graph.fig)
```

```@docs
SomeGraphs.Common.LogBase
```

**Examples:**

Log 2:

```@example
using SomeGraphs
graph = distribution_graph(; distribution = DistributionData(; values = VectorValuesData([0, 0, 1, 1, 1, 3])))
graph.configuration.value_axis.scale.log_base = Log2Base
graph.configuration.value_axis.scale.log_regularization = 1
using PlotlyDocumenter
to_documenter(graph.fig)
```

Log 10:

```@example
using SomeGraphs
graph = distribution_graph(; distribution = DistributionData(; values = VectorValuesData([0, 0, 1, 1, 1, 3])))
graph.configuration.value_axis.scale.log_base = Log10Base
graph.configuration.value_axis.scale.log_regularization = 1e-5
using PlotlyDocumenter
to_documenter(graph.fig)
```

```@docs
SomeGraphs.Common.LegendConfiguration
SomeGraphs.Common.SizesConfiguration
SomeGraphs.Common.LineConfiguration
SomeGraphs.Common.LineStyle
SomeGraphs.Common.ValuesOrientation
SomeGraphs.Common.BandsConfiguration
SomeGraphs.Common.BandConfiguration
SomeGraphs.Common.BandsData
SomeGraphs.Common.ColorsConfiguration
SomeGraphs.Common.ContinuousColors
SomeGraphs.Common.CategoricalColors
SomeGraphs.Common.AutomaticColors
SomeGraphs.Common.EMPTY_CATEGORY_COLOR
SomeGraphs.Common.categorical_palette
SomeGraphs.Common.NAMED_COLOR_SCALES
SomeGraphs.Common.COLOR_SCALES_LOCK
```

```@docs
SomeGraphs.Common.AnnotationData
SomeGraphs.Common.AnnotationSize
SomeGraphs.Common.SubGraphsConfiguration
SomeGraphs.Common.VectorValuesData
SomeGraphs.Common.VectorEntitiesData
SomeGraphs.Common.VectorHoverLine
SomeGraphs.Common.VectorHoverValues
SomeGraphs.Common.ArrangementData
SomeGraphs.Common.SidePlacement
SomeGraphs.Common.GraphSizes
SomeGraphs.Common.PixelRectangle
SomeGraphs.Common.GenericSize
SomeGraphs.Common.PixelSize
SomeGraphs.Common.MaybePixelSize
SomeGraphs.Common.GenericRange
SomeGraphs.Common.Range
SomeGraphs.Common.MaybeRange
SomeGraphs.Common.MatrixValuesData
SomeGraphs.Common.MatrixEntitiesData
SomeGraphs.Common.MatrixHoverLine
SomeGraphs.Common.MatrixHoverValues
```

## Index

```@index
Pages = ["common.md"]
```
