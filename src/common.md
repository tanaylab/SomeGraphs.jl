# Common

```@meta
DocTestSetup = quote
  using SomeGraphs
  using PlotlyBase
end
```

```@docs
SomeGraphs.Common
SomeGraphs.SomeGraphsSchema.Graph
SomeGraphs.SomeGraphsSchema.AbstractGraphConfiguration
SomeGraphs.SomeGraphsSchema.AbstractGraphData
SomeGraphs.SomeGraphsSchema.AbstractPartData
SomeGraphs.Common.PlotlyFigure
SomeGraphs.SomeGraphsSchema.DrawingFormat
SomeGraphs.SomeGraphsSchema.FILE_SUFFIXES
SomeGraphs.SomeGraphsSchema.DEFAULT_BASE_PATHS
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

**Graph properties:**

A graph has these properties beside its `data` and its `configuration`:

  - `.fig` is the figure, as a `PlotlyFigure` (see [`graph_to_figure`](@ref)). Interactive environments (such as Jupyter
    notebooks or a Plotly-aware IDE) display it.
  - `.json` is the same figure as a JSON string. It hands the graph over to another programming language (e.g., to
    display it in a Python or R Jupyter notebook).
  - `.scripted_json` is a `ScriptedFigure` (see [`FigureKind`](@ref)), for a front end which runs
    [`SOME_GRAPHS_SCRIPT`](@ref).
  - `.html` is an HTML page, which loads plotly.js and SomeGraphs.js from the internet. `.standalone_html` is a page
    which includes them, so it works offline (see [`graph_to_html`](@ref)).
  - `.svg` and `.png` are static images of the graph (see [`graph_to_image`](@ref)).
  - `.sizes` is the [`GraphSizes`](@ref) of the graph's figure, in pixels. Reading it lays out the figure.

!!! note

    Call [`save_graph`](@ref) to save the graph to a file. Calling `savefig` on the `.fig` doesn't obey the graph's
    size.

```@docs
SomeGraphs.SomeGraphsSchema.FigureConfiguration
SomeGraphs.SomeGraphsSchema.Stacking
```

**Examples:**

Default (serves as a baseline to compare with when modifying options):

```@example
using SomeGraphs
graph =
    distribution_graph(; distribution = DistributionData(; values = VectorValuesData(; vector = [0, 0, 1, 1, 1, 3])))
using PlotlyDocumenter
to_documenter(graph.fig)
```

Reduced size:

```@example
using SomeGraphs
graph =
    distribution_graph(; distribution = DistributionData(; values = VectorValuesData(; vector = [0, 0, 1, 1, 1, 3])))
graph.configuration.figure.size.width = 300
graph.configuration.figure.size.height = 300
using PlotlyDocumenter
to_documenter(graph.fig)
```

Change colors:

```@example
using SomeGraphs
graph =
    distribution_graph(; distribution = DistributionData(; values = VectorValuesData(; vector = [0, 0, 1, 1, 1, 3])))
graph.configuration.figure.background_color = "lightyellow"
graph.configuration.figure.paper_color = "lightgrey"
using PlotlyDocumenter
to_documenter(graph.fig)
```

```@docs
SomeGraphs.SomeGraphsSchema.MarginsConfiguration
```

**Examples:**

Increased margins:

```@example
using SomeGraphs
graph =
    distribution_graph(; distribution = DistributionData(; values = VectorValuesData(; vector = [0, 0, 1, 1, 1, 3])))
graph.configuration.figure.margins.left = 100
graph.configuration.figure.margins.right = 200
graph.configuration.figure.margins.top = 150
graph.configuration.figure.margins.bottom = 250
using PlotlyDocumenter
to_documenter(graph.fig)
```

```@docs
SomeGraphs.SomeGraphsSchema.FontConfiguration
SomeGraphs.SomeGraphsSchema.BundledFont
```

**Examples:**

Bold tick labels and an italic axis title:

```@example
using SomeGraphs
graph =
    distribution_graph(; distribution = DistributionData(; values = VectorValuesData(; vector = [0, 0, 1, 1, 1, 3])))
graph.configuration.value_axis.ticks_font.is_bold = true
graph.configuration.value_axis.title = "Values"
graph.configuration.value_axis.title_font.is_italic = true
using PlotlyDocumenter
to_documenter(graph.fig)
```

```@docs
SomeGraphs.SomeGraphsSchema.AxisConfiguration
SomeGraphs.SomeGraphsSchema.AxisPosition
SomeGraphs.SomeGraphsSchema.ScaleConfiguration
SomeGraphs.Common.is_specified_field
SomeGraphs.Common.is_relevant_field
SomeGraphs.SomeGraphsSchema.AXIS_FACTS
SomeGraphs.SomeGraphsSchema.AXIS_FIELD_HIDERS
```

**Examples:**

Disable ticks:

```@example
using SomeGraphs
graph =
    distribution_graph(; distribution = DistributionData(; values = VectorValuesData(; vector = [0, 0, 1, 1, 1, 3])))
graph.configuration.value_axis.show_ticks = false
using PlotlyDocumenter
to_documenter(graph.fig)
```

Disable grid:

```@example
using SomeGraphs
graph =
    distribution_graph(; distribution = DistributionData(; values = VectorValuesData(; vector = [0, 0, 1, 1, 1, 3])))
graph.configuration.value_axis.show_grid = false
using PlotlyDocumenter
to_documenter(graph.fig)
```

Override grid color:

```@example
using SomeGraphs
graph =
    distribution_graph(; distribution = DistributionData(; values = VectorValuesData(; vector = [0, 0, 1, 1, 1, 3])))
graph.configuration.value_axis.grid_color = "red"
using PlotlyDocumenter
to_documenter(graph.fig)
```

Override range:

```@example
using SomeGraphs
graph =
    distribution_graph(; distribution = DistributionData(; values = VectorValuesData(; vector = [0, 0, 1, 1, 1, 3])))
graph.configuration.value_axis.scale.minimum = 1
graph.configuration.value_axis.scale.maximum = 4
using PlotlyDocumenter
to_documenter(graph.fig)
```

Percent:

```@example
using SomeGraphs
graph =
    distribution_graph(; distribution = DistributionData(; values = VectorValuesData(; vector = [0, 0, 1, 1, 1, 3])))
graph.configuration.value_axis.scale.percent = 1
using PlotlyDocumenter
to_documenter(graph.fig)
```

```@docs
SomeGraphs.SomeGraphsSchema.LogBase
```

**Examples:**

Log 2:

```@example
using SomeGraphs
graph =
    distribution_graph(; distribution = DistributionData(; values = VectorValuesData(; vector = [0, 0, 1, 1, 1, 3])))
graph.configuration.value_axis.scale.log_base = Log2Base
graph.configuration.value_axis.scale.log_regularization = 1
using PlotlyDocumenter
to_documenter(graph.fig)
```

Log 10:

```@example
using SomeGraphs
graph =
    distribution_graph(; distribution = DistributionData(; values = VectorValuesData(; vector = [0, 0, 1, 1, 1, 3])))
graph.configuration.value_axis.scale.log_base = Log10Base
graph.configuration.value_axis.scale.log_regularization = 1e-5
using PlotlyDocumenter
to_documenter(graph.fig)
```

```@docs
SomeGraphs.SomeGraphsSchema.LegendConfiguration
SomeGraphs.SomeGraphsSchema.SizesConfiguration
SomeGraphs.SomeGraphsSchema.LineConfiguration
SomeGraphs.SomeGraphsSchema.LineStyle
SomeGraphs.SomeGraphsSchema.ValuesOrientation
SomeGraphs.SomeGraphsSchema.BandsConfiguration
SomeGraphs.SomeGraphsSchema.BandConfiguration
SomeGraphs.SomeGraphsSchema.BandsData
SomeGraphs.SomeGraphsSchema.ColorsConfiguration
SomeGraphs.SomeGraphsSchema.Palette
SomeGraphs.SomeGraphsSchema.NamedPalette
SomeGraphs.SomeGraphsSchema.ContinuousPalette
SomeGraphs.SomeGraphsSchema.CategoricalPalette
SomeGraphs.SomeGraphsSchema.ComputedCategoricalPalette
SomeGraphs.SomeGraphsSchema.NumericPalette
SomeGraphs.SomeGraphsSchema.AutomaticColors
SomeGraphs.SomeGraphsSchema.EMPTY_CATEGORY_COLOR
SomeGraphs.Common.EMPTY_CATEGORY_COLOR
SomeGraphs.Common.categorical_palette
SomeGraphs.SomeGraphsSchema.NAMED_COLOR_SCALES
SomeGraphs.Common.NAMED_COLOR_SCALES
SomeGraphs.Common.COLOR_SCALES_LOCK
SomeGraphs.SomeGraphsSchema.AnnotationData
SomeGraphs.SomeGraphsSchema.AnnotationSize
SomeGraphs.SomeGraphsSchema.SubGraphsConfiguration
SomeGraphs.SomeGraphsSchema.VectorValuesData
SomeGraphs.SomeGraphsSchema.VectorEntitiesData
SomeGraphs.SomeGraphsSchema.VectorHoverLine
SomeGraphs.SomeGraphsSchema.VectorHoverValues
SomeGraphs.SomeGraphsSchema.VectorHoverTexts
SomeGraphs.SomeGraphsSchema.ArrangementData
SomeGraphs.SomeGraphsSchema.SidePlacement
SomeGraphs.SomeGraphsSchema.GraphSizes
SomeGraphs.SomeGraphsSchema.PixelRectangle
SomeGraphs.Common.GenericSize
SomeGraphs.SomeGraphsSchema.PixelSize
SomeGraphs.SomeGraphsSchema.MaybePixelSize
SomeGraphs.SomeGraphsSchema.FloatSize
SomeGraphs.SomeGraphsSchema.MaybeFloatSize
SomeGraphs.Common.GenericRange
SomeGraphs.Common.Range
SomeGraphs.Common.MaybeRange
SomeGraphs.SomeGraphsSchema.MatrixValuesData
SomeGraphs.SomeGraphsSchema.MatrixEntitiesData
SomeGraphs.SomeGraphsSchema.MatrixHoverLine
SomeGraphs.SomeGraphsSchema.MatrixHoverValues
SomeGraphs.SomeGraphsSchema.MatrixHoverTexts
```

**Puts and hovers:**

A put through the view of an annotation adds a line of its values to the hovers of the axis entries. For example,
[`put_vector_data!`](@ref SomeGraphs.Sources.put_vector_data!) into
[`rows_annotations_colors_vector_fields`](@ref SomeGraphs.SomeGraphsSchema.rows_annotations_colors_vector_fields) does
this. Setting the `values` of the annotation directly adds no such line.
[`add_hovers!`](@ref SomeGraphs.Sources.add_hovers!) adds a hover line to any entities.

**Arranging by a matrix:**

A rows `arrange_by` matrix is read by rows. It is faster in row-major layout (e.g., the transpose of a column-major
matrix), but any layout works.

## Index

```@index
Pages = ["common.md"]
```
