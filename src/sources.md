# Sources

```@meta
DocTestSetup = quote
  using SomeGraphs
end
```

```@docs
SomeGraphs.Sources
SomeGraphs.SomeGraphsSchema.AbstractFields
SomeGraphs.SomeGraphsSchema.AbstractConfigurationFields
```

## Vectors

## Types

```@docs
SomeGraphs.SomeGraphsSchema.VectorFields
SomeGraphs.SomeGraphsSchema.AxisVectorFields
SomeGraphs.SomeGraphsSchema.ColorsVectorFields
SomeGraphs.SomeGraphsSchema.SizesVectorFields
SomeGraphs.SomeGraphsSchema.VectorDataFields
SomeGraphs.SomeGraphsSchema.AxisConfigurationFields
SomeGraphs.SomeGraphsSchema.ColorsConfigurationFields
SomeGraphs.SomeGraphsSchema.SizesConfigurationFields
```

### Accessors

#### Vector Data Fields

```@docs
SomeGraphs.SomeGraphsSchema.rows_groups_vector_data_fields
SomeGraphs.SomeGraphsSchema.rows_subgroups_vector_data_fields
SomeGraphs.SomeGraphsSchema.rows_order_by_vector_data_fields
SomeGraphs.SomeGraphsSchema.columns_groups_vector_data_fields
SomeGraphs.SomeGraphsSchema.columns_subgroups_vector_data_fields
SomeGraphs.SomeGraphsSchema.columns_order_by_vector_data_fields
```

#### Axis Vector Fields

```@docs
SomeGraphs.SomeGraphsSchema.x_axis_vector_fields
SomeGraphs.SomeGraphsSchema.y_axis_vector_fields
SomeGraphs.SomeGraphsSchema.values_axis_vector_fields
SomeGraphs.SomeGraphsSchema.distribution_axis_vector_fields
```

#### Colors Vector Fields

```@docs
SomeGraphs.SomeGraphsSchema.points_colors_vector_fields
SomeGraphs.SomeGraphsSchema.borders_colors_vector_fields
SomeGraphs.SomeGraphsSchema.edges_colors_vector_fields
SomeGraphs.SomeGraphsSchema.colors_vector_fields
SomeGraphs.SomeGraphsSchema.annotations_colors_vector_fields
SomeGraphs.SomeGraphsSchema.rows_annotations_colors_vector_fields
SomeGraphs.SomeGraphsSchema.columns_annotations_colors_vector_fields
```

### Sizes Vector Fields

```@docs
SomeGraphs.SomeGraphsSchema.points_sizes_vector_fields
SomeGraphs.SomeGraphsSchema.borders_sizes_vector_fields
SomeGraphs.SomeGraphsSchema.edges_sizes_vector_fields
```

#### Entities

The entities are shared by all the roles of the same thing, so writing them through any role is seen by all. Reach them
directly to add a hover line, or to hide entities with a mask, without filling any role.

```@docs
SomeGraphs.SomeGraphsSchema.points_entities
SomeGraphs.SomeGraphsSchema.edges_entities
SomeGraphs.SomeGraphsSchema.bars_entities
SomeGraphs.SomeGraphsSchema.distribution_entities
SomeGraphs.SomeGraphsSchema.rows_entities
SomeGraphs.SomeGraphsSchema.columns_entities
SomeGraphs.SomeGraphsSchema.rows_arrangement
SomeGraphs.SomeGraphsSchema.columns_arrangement
```

#### Sides

A side of a heatmap stands for its data, configuration and placement together, for copying one side onto another.

```@docs
SomeGraphs.SomeGraphsSchema.HeatmapSide
SomeGraphs.SomeGraphsSchema.rows_side
SomeGraphs.SomeGraphsSchema.columns_side
SomeGraphs.SomeGraphsSchema.side_data
SomeGraphs.SomeGraphsSchema.side_configuration
SomeGraphs.SomeGraphsSchema.side_placement
```

## Matrices

### Types

```@docs
SomeGraphs.SomeGraphsSchema.MatrixFields
SomeGraphs.SomeGraphsSchema.MatrixDataFields
SomeGraphs.SomeGraphsSchema.MatrixConfigurationFields
```

### Accessors

```@docs
SomeGraphs.SomeGraphsSchema.entries_matrix_fields
```

## Parts

### Types

```@docs
SomeGraphs.SomeGraphsSchema.PartFields
```

### Creators

```@docs
SomeGraphs.SomeGraphsSchema.add_series!
SomeGraphs.SomeGraphsSchema.add_line!
SomeGraphs.SomeGraphsSchema.add_distribution!
SomeGraphs.SomeGraphsSchema.add_annotation!
SomeGraphs.SomeGraphsSchema.add_rows_annotation!
SomeGraphs.SomeGraphsSchema.add_columns_annotation!
```

### Accessors

```@docs
SomeGraphs.SomeGraphsSchema.series_part_fields
SomeGraphs.SomeGraphsSchema.distribution_part_fields
SomeGraphs.SomeGraphsSchema.line_part_fields
```

## Sinks

A data source doesn't need to know which view it is filling, or how many. It takes `Sinks` and walks them with
`visit_data_sinks` or `visit_configuration_sinks`, writing a method per leaf it fills and an explicit no-op for the
leaves it ignores.

```@docs
SomeGraphs.SomeGraphsSchema.VectorDataLeaf
SomeGraphs.SomeGraphsSchema.MatrixDataLeaf
SomeGraphs.SomeGraphsSchema.DataLeaf
SomeGraphs.SomeGraphsSchema.ConfigurationLeaf
SomeGraphs.SomeGraphsSchema.AnyLeaf
SomeGraphs.SomeGraphsSchema.DataContainer
SomeGraphs.SomeGraphsSchema.ConfigurationContainer
SomeGraphs.SomeGraphsSchema.AnyContainer
SomeGraphs.SomeGraphsSchema.DataSink
SomeGraphs.SomeGraphsSchema.ConfigurationSink
SomeGraphs.SomeGraphsSchema.AnySink
SomeGraphs.SomeGraphsSchema.Sinks
SomeGraphs.SomeGraphsSchema.VectorDataSinks
SomeGraphs.SomeGraphsSchema.MatrixDataSinks
SomeGraphs.SomeGraphsSchema.visit_data_sinks
SomeGraphs.SomeGraphsSchema.visit_configuration_sinks
SomeGraphs.Sources.matrix_sink_error
SomeGraphs.Sources.vector_sink_error
```

Every walk goes through `visit_graph_parts`, which calls its visitor on every struct of a graph or of some sinks. Use it
directly to change a whole graph (e.g. to hide all its legends). The two sink visitors above are its use by data
sources. Each struct which a graph or a view holds has a method of it. A new struct needs one too.

```@docs
SomeGraphs.SomeGraphsSchema.visit_graph_parts
SomeGraphs.Common.visit_graph_fields
SomeGraphs.Common.visit_graph_leaf
```

## Puts

Generic data sources, putting data a caller already has into any sinks. A specific data source fetches its data and
hands it to these, then says how to show it.

```@docs
SomeGraphs.SomeGraphsSchema.put_vector_data!
SomeGraphs.SomeGraphsSchema.put_vector_names_data!
SomeGraphs.SomeGraphsSchema.put_vector_mask_data!
SomeGraphs.SomeGraphsSchema.put_vector_order_data!
SomeGraphs.SomeGraphsSchema.put_vector_tree_data!
SomeGraphs.SomeGraphsSchema.put_matrix_data!
SomeGraphs.SomeGraphsSchema.put_matrix_names_data!
SomeGraphs.SomeGraphsSchema.put_entities_data!
SomeGraphs.SomeGraphsSchema.put_arrangement_data!
```

## Gets

Reading back the names the sinks already hold, so a data source can fill entities which were named before, without
being told again which entries they are.

```@docs
SomeGraphs.SomeGraphsSchema.get_vector_names_data
SomeGraphs.SomeGraphsSchema.get_matrix_names_data
SomeGraphs.SomeGraphsSchema.MatrixNames
```

## Copying Sides

A side of a heatmap is a data source too, for laying out another heatmap the same way. Each of these copies one part
of a side, so the two graphs stay independent afterwards. All but the placement are plain copies of inputs; the
placement is computed, so putting it is special (see [`put_placement!`](@ref)).

```@docs
SomeGraphs.SomeGraphsSchema.copy_side!
SomeGraphs.SomeGraphsSchema.copy_entities!
SomeGraphs.SomeGraphsSchema.copy_arrangement!
SomeGraphs.SomeGraphsSchema.copy_annotations!
SomeGraphs.SomeGraphsSchema.copy_configuration!
SomeGraphs.SomeGraphsSchema.put_placement!
```

**Example:**

Show a second heatmap of other values with the rows laid out, grouped and annotated as in the first:

```julia
copy_side!(; destination = rows_side(other), source = rows_side(graph), placement = side_placement(rows_side(graph)))
```

## Bodies

Each put, get, copy and visit above checks its arguments, then calls its body.

```@docs
SomeGraphs.SomeGraphsSchema.visit_graph_parts_body
SomeGraphs.SomeGraphsSchema.visit_data_sinks_body
SomeGraphs.SomeGraphsSchema.visit_configuration_sinks_body
SomeGraphs.SomeGraphsSchema.put_vector_data_body!
SomeGraphs.SomeGraphsSchema.put_vector_names_data_body!
SomeGraphs.SomeGraphsSchema.put_vector_mask_data_body!
SomeGraphs.SomeGraphsSchema.put_vector_order_data_body!
SomeGraphs.SomeGraphsSchema.put_vector_tree_data_body!
SomeGraphs.SomeGraphsSchema.put_matrix_data_body!
SomeGraphs.SomeGraphsSchema.put_matrix_names_data_body!
SomeGraphs.SomeGraphsSchema.put_entities_data_body!
SomeGraphs.SomeGraphsSchema.put_arrangement_data_body!
SomeGraphs.SomeGraphsSchema.get_vector_names_data_body
SomeGraphs.SomeGraphsSchema.get_matrix_names_data_body
SomeGraphs.SomeGraphsSchema.copy_side_body!
SomeGraphs.SomeGraphsSchema.copy_entities_body!
SomeGraphs.SomeGraphsSchema.copy_arrangement_body!
SomeGraphs.SomeGraphsSchema.copy_annotations_body!
SomeGraphs.SomeGraphsSchema.copy_configuration_body!
SomeGraphs.SomeGraphsSchema.put_placement_body!
```

## Hovers

```@docs
SomeGraphs.SomeGraphsSchema.add_hovers!
SomeGraphs.SomeGraphsSchema.add_hovers_body!
```

### Hover Formats

A hover line shows a value as text. By default a floating point value has 3 significant digits, and any other value
is as Julia prints it. A `hover_format` given to a put (see [`put_vector_data!`](@ref)) shows it differently, e.g. as a
percent to match a percent axis.

```@docs
SomeGraphs.SomeGraphsSchema.HoverFormat
SomeGraphs.SomeGraphsSchema.BaseHoverFormat
SomeGraphs.SomeGraphsSchema.NumberFormat
SomeGraphs.SomeGraphsSchema.PercentFormat
SomeGraphs.SomeGraphsSchema.ScientificFormat
SomeGraphs.SomeGraphsSchema.LogFormat
SomeGraphs.SomeGraphsSchema.DEFAULT_HOVER_FORMAT
SomeGraphs.SomeGraphsSchema.number_format
SomeGraphs.SomeGraphsSchema.number_format_body
SomeGraphs.SomeGraphsSchema.percent_format
SomeGraphs.SomeGraphsSchema.percent_format_body
SomeGraphs.SomeGraphsSchema.log_hover_format
SomeGraphs.SomeGraphsSchema.log_hover_format_body
SomeGraphs.SomeGraphsSchema.scientific_format
SomeGraphs.SomeGraphsSchema.scientific_format_body
```

**Example:**

One source function, writing a vector of values as the values of a role and as a hover line. It says what to do with a
`VectorTitledData` and with a `VectorEntitiesData`, and `visit_data_sinks` finds them in whatever it is given. Given a
matrix struct, it fails rather than silently doing nothing, since it says nothing about those:

```@example
using SomeGraphs

function source!(
    sinks::Union{AnyContainer, ConfigurationLeaf, Tuple, AbstractVector},
    values::AbstractVector{<:Real},
    title::AbstractString,
)::Nothing
    visit_data_sinks(sinks) do sink
        return source!(sink, values, title)
    end
    return nothing
end

function source!(values_data::VectorTitledData, values::AbstractVector{<:Real}, title::AbstractString)::Nothing
    values_data.vector = values
    values_data.title = title
    return nothing
end

function source!(entities::VectorEntitiesData, values::AbstractVector{<:Real}, title::AbstractString)::Nothing
    add_hovers!(entities, string.(values); title)
    return nothing
end

graph = points_graph()
source!(x_axis_vector_fields(graph), collect(0:10) .* 10, "X")
source!(y_axis_vector_fields(graph), collect(0:10) .^ 2, "Y")
source!(points_colors_vector_fields(graph), collect(0:10), "Color")
render_graph(graph; format = SvgFormat)
```

All three roles share the points' entities, so each call adds one hover line to the same entities, and the points end
up with three. Had they been passed together in one call, `visit_data_sinks` would have visited those entities once,
and the hover would have been added once.

## Index

```@index
Pages = ["sources.md"]
```
