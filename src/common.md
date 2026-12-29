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
SomeGraphs.Common.graph_to_wire
SomeGraphs.SomeGraphsSchema.validate_graph
SomeGraphs.SomeGraphsSchema.validate_graph_body
SomeGraphs.SomeGraphsSchema.compile_graph
SomeGraphs.SomeGraphsSchema.compile_graph_body
SomeGraphs.Common.GraphFigure
SomeGraphs.Common.figure_to_json
SomeGraphs.SomeGraphsSchema.render_graph
SomeGraphs.SomeGraphsSchema.render_graph_body
SomeGraphs.Common.Drawing
SomeGraphs.Common.Drawings
SomeGraphs.SomeGraphsSchema.show_graph
SomeGraphs.SomeGraphsSchema.show_graph_body
SomeGraphs.SomeGraphsSchema.save_graph
SomeGraphs.SomeGraphsSchema.save_graph_body
SomeGraphs.Common.show_drawing
SomeGraphs.Common.save_drawing
SomeGraphs.SomeGraphsSchema.set_figure_defaults
SomeGraphs.SomeGraphsSchema.set_figure_defaults_body
SomeGraphs.SomeGraphsSchema.default_figure_format
SomeGraphs.SomeGraphsSchema.default_figure_format_body
SomeGraphs.SomeGraphsSchema.default_figure_directory
SomeGraphs.SomeGraphsSchema.default_figure_directory_body
SomeGraphs.SomeGraphsSchema.default_draw_seconds_per_entry
SomeGraphs.SomeGraphsSchema.default_draw_seconds_per_entry_body
```

```@docs
SomeGraphs.SomeGraphsSchema.FigureConfiguration
SomeGraphs.SomeGraphsSchema.Stacking
SomeGraphs.SomeGraphsSchema.MarginsConfiguration
SomeGraphs.SomeGraphsSchema.FontConfiguration
SomeGraphs.SomeGraphsSchema.BundledFont
SomeGraphs.SomeGraphsSchema.AxisConfiguration
SomeGraphs.SomeGraphsSchema.AxisPosition
SomeGraphs.SomeGraphsSchema.ScaleConfiguration
SomeGraphs.SomeGraphsSchema.is_specified_field
SomeGraphs.SomeGraphsSchema.is_specified_field_body
SomeGraphs.SomeGraphsSchema.is_relevant_field
SomeGraphs.SomeGraphsSchema.is_relevant_field_body
SomeGraphs.SomeGraphsSchema.AXIS_FACTS
SomeGraphs.SomeGraphsSchema.AXIS_FIELD_HIDERS
SomeGraphs.SomeGraphsSchema.LogBase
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
SomeGraphs.SomeGraphsSchema.SingleCategoricalPalette
SomeGraphs.SomeGraphsSchema.CombinedCategoricalPalette
SomeGraphs.SomeGraphsSchema.NumericPalette
SomeGraphs.SomeGraphsSchema.AutomaticColors
SomeGraphs.SomeGraphsSchema.EMPTY_CATEGORY_COLOR
SomeGraphs.Common.EMPTY_CATEGORY_COLOR
SomeGraphs.SomeGraphsSchema.categorical_palette
SomeGraphs.SomeGraphsSchema.categorical_palette_body
SomeGraphs.SomeGraphsSchema.NAMED_COLOR_SCALES
SomeGraphs.SomeGraphsSchema.AnnotationData
SomeGraphs.SomeGraphsSchema.AnnotationSize
SomeGraphs.SomeGraphsSchema.SubGraphsConfiguration
SomeGraphs.SomeGraphsSchema.VectorTitledData
SomeGraphs.SomeGraphsSchema.VectorOnlyData
SomeGraphs.SomeGraphsSchema.VectorEntitiesData
SomeGraphs.SomeGraphsSchema.VectorHoverLine
SomeGraphs.SomeGraphsSchema.VectorHoverValues
SomeGraphs.SomeGraphsSchema.VectorHoverTexts
SomeGraphs.SomeGraphsSchema.ArrangementData
SomeGraphs.SomeGraphsSchema.SidePlacement
SomeGraphs.SomeGraphsSchema.GraphSizes
SomeGraphs.SomeGraphsSchema.PixelRectangle
SomeGraphs.SomeGraphsSchema.PixelSize
SomeGraphs.SomeGraphsSchema.MaybePixelSize
SomeGraphs.SomeGraphsSchema.FloatSize
SomeGraphs.SomeGraphsSchema.MaybeFloatSize
SomeGraphs.Common.GenericRange
SomeGraphs.Common.Range
SomeGraphs.Common.MaybeRange
SomeGraphs.SomeGraphsSchema.MatrixTitledData
SomeGraphs.SomeGraphsSchema.MatrixEntitiesData
SomeGraphs.SomeGraphsSchema.MatrixHoverLine
SomeGraphs.SomeGraphsSchema.MatrixHoverValues
SomeGraphs.SomeGraphsSchema.MatrixHoverTexts
```

**Examples:**

The settings every kind of graph shares are shown in [the common examples](examples_common.md), [the colors and sizes
examples](examples_colors_and_sizes.md) and [the hovers and entities examples](examples_hovers_and_entities.md).

**Puts and hovers:**

A put through the view of an annotation adds a line of its values to the hovers of the axis entries. For example,
[`put_vector_data!`](@ref SomeGraphs.SomeGraphsSchema.put_vector_data!) into
[`rows_annotations_colors_vector_fields`](@ref SomeGraphs.SomeGraphsSchema.rows_annotations_colors_vector_fields) does
this. Setting the `values` of the annotation directly adds no such line.
[`add_hovers!`](@ref SomeGraphs.SomeGraphsSchema.add_hovers!) adds a hover line to any entities.

**Arranging by a matrix:**

A rows `arrange_by` matrix is read by rows. It is faster in row-major layout (e.g., the transpose of a column-major
matrix), but any layout works.

## Index

```@index
Pages = ["common.md"]
```
