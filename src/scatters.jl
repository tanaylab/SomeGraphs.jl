"""
Graphs for showing scatter points and/or lines.
"""
module Scatters

export AnyDirection
export AwayFromBottomLeftDirection
export AwayFromBottomRightDirection
export AwayFromCenterDirection
export AwayFromFallingDiagonalDirection
export AwayFromRisingDiagonalDirection
export AwayFromTopLeftDirection
export AwayFromTopRightDirection
export BordersData
export DownDirection
export DownLeftDirection
export DownRightDirection
export EdgesData
export LabelDirection
export LabelsConfiguration
export LeftDirection
export LineData
export LineGraph
export LineGraphConfiguration
export LineGraphData
export LinesGraph
export LinesGraphConfiguration
export LinesGraphData
export PointsData
export PointsGraph
export PointsGraphConfiguration
export PointsGraphData
export RightDirection
export ScattersConfiguration
export SelectionData
export TowardsBottomLeftDirection
export TowardsBottomRightDirection
export TowardsCenterDirection
export TowardsFallingDiagonalDirection
export TowardsRisingDiagonalDirection
export TowardsTopLeftDirection
export TowardsTopRightDirection
export UpDirection
export UpLeftDirection
export UpRightDirection
export line_graph
export lines_graph
export points_density
export points_graph

using ..Common
using ..Utilities
using ..Validations

using KernelDensity
using PlotlyBase

import ..Common.SOME_GRAPHS_AXIS_LINES_KEY
import ..Common.SOME_GRAPHS_LABELS_KEY
import ..Common.categorical_colors_dict
import ..Common.ensure_cached_scale
import ..Common.validate_axis_fields
import ..Common.validate_entities_order
import ..Common.validate_hover_lines_length
import ..Common.validate_some_are_shown
import ..Common.visit_graph_fields
import ..Utilities.CATEGORICAL_LEGEND_ORDER
import ..Utilities.FAR_TRACE_RANGE_SPANS
import ..Utilities.PixelPatches
import ..Utilities.SIZES_LEGEND_ORDER
import ..Utilities.SidePanelItem
import ..Utilities.add_markers!
import ..Utilities.as_string
import ..Utilities.axis_line_place
import ..Utilities.dict_value
import ..Utilities.far_range
import ..Utilities.finalize_layout
import ..Utilities.layout_meta
import ..Utilities.least_net_data_size
import ..Utilities.legend_side_panel_items
import ..Utilities.plotly_continuous_color
import ..Utilities.plotly_default_colors_scale_name
import ..Utilities.plotly_font
import ..Utilities.set_layout_pixel_patches!
import ..Utilities.set_layout_ui_revision!
import ..Utilities.shown_indices
import ..Utilities.trace_uid
import ..Utilities.used_data_rectangle
import ..Utilities.vector_length
import ..Utilities.zero_forced_range
import ..Validations.Maybe

"""
    @kwdef mutable struct ScattersConfiguration <: Validated
        colors::ColorsConfiguration = ColorsConfiguration()
        sizes::SizesConfiguration = SizesConfiguration()
        outline_width::Float32 = 1
        outline_color::String = "white"
    end

Configure points (or borders, which are just larger points drawn under the actual points) or edges in a scatter graph.
Point sizes are the diameter of the points. Border sizes are added to the point sizes. Edge sizes are the width of the
lines. Points without size data are drawn in the middle of their range of sizes (12 pixels by default). Borders and
edges without size data are drawn at the smallest size.

Each point, border or edge is drawn with an outline of the `outline_width` (in pixels) and the `outline_color`. The
outline separates overlapping points: each point's outline is drawn over the points drawn before it. An outline of an
edge is a solid line under it, even if the edge is dashed. An `outline_width` of 0 draws no outlines.
"""
@kwdef mutable struct ScattersConfiguration <: Validated
    colors::ColorsConfiguration = ColorsConfiguration()
    sizes::SizesConfiguration = SizesConfiguration()
    outline_width::Float32 = 1
    outline_color::String = "white"
end

function Common.visit_graph_parts(visitor::Function, part::ScattersConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, scatters_configuration::ScattersConfiguration)::Nothing
    validate_field(context, "colors", scatters_configuration.colors)
    validate_field(context, "sizes", scatters_configuration.sizes)
    validate_in(context, "outline_width") do
        validate_is_finite(context, scatters_configuration.outline_width)
        validate_is_at_least(context, scatters_configuration.outline_width, 0)
        return nothing
    end
    validate_in(context, "outline_color") do
        validate_is_color(context, scatters_configuration.outline_color)
        return nothing
    end
    return nothing
end

"""
The general direction of a point's label from the point (see [`LabelsConfiguration`](@ref)). The label is placed near
this direction, as far as it fits without hiding other labels or points. All directions are on the screen.

`AnyDirection` is for a label whose direction doesn't matter. It is placed wherever it fits best. Among places which
fit equally well, it prefers those closer to above its point.

`UpDirection`, `UpRightDirection`, `RightDirection`, `DownRightDirection`, `DownDirection`, `DownLeftDirection`,
`LeftDirection` and `UpLeftDirection` are the same for every point.

The rest depend on where the point is in the rectangle of the shown values. `AwayFromCenterDirection` and
`TowardsCenterDirection` are relative to the rectangle's center. `AwayFromRisingDiagonalDirection` and
`TowardsRisingDiagonalDirection` are perpendicular (on the screen) to the rectangle's rising diagonal, from its bottom
left corner to its top right corner. `AwayFromFallingDiagonalDirection` and `TowardsFallingDiagonalDirection` are
perpendicular to its falling diagonal, from its top left corner to its bottom right corner. `AwayFromTopLeftDirection`,
`TowardsTopLeftDirection`, `AwayFromTopRightDirection`, `TowardsTopRightDirection`, `AwayFromBottomLeftDirection`,
`TowardsBottomLeftDirection`, `AwayFromBottomRightDirection` and `TowardsBottomRightDirection` are relative to one of
the rectangle's corners. A point exactly at the center, on the diagonal, or at the corner, has its label above it.
"""
@enum LabelDirection begin
    AnyDirection
    UpDirection
    UpRightDirection
    RightDirection
    DownRightDirection
    DownDirection
    DownLeftDirection
    LeftDirection
    UpLeftDirection
    AwayFromCenterDirection
    TowardsCenterDirection
    AwayFromRisingDiagonalDirection
    TowardsRisingDiagonalDirection
    AwayFromFallingDiagonalDirection
    TowardsFallingDiagonalDirection
    AwayFromTopLeftDirection
    TowardsTopLeftDirection
    AwayFromTopRightDirection
    TowardsTopRightDirection
    AwayFromBottomLeftDirection
    TowardsBottomLeftDirection
    AwayFromBottomRightDirection
    TowardsBottomRightDirection
end

"""
    @kwdef mutable struct LabelsConfiguration <: Validated
        font::FontConfiguration = FontConfiguration(; size = 12, is_bold = true)
        color::Maybe{String} = "black"
        background_color::Maybe{String} = nothing
        border::LineConfiguration = LineConfiguration(; style = nothing)
        line::LineConfiguration = LineConfiguration(; width = 1, color = "grey")
    end

Configure the labels of the points of a [`PointsGraphData`](@ref) which have a direction in its `label_directions`.
Each label is the name of its point, shown next to the point in the general direction given for it (see
[`LabelDirection`](@ref)), and connected to it by a `line`. SomeGraphs places the labels so they hide each other and
the points as little as possible. An interactive figure places them again whenever it is resized or zoomed. Labels of
points outside the shown range of a zoomed figure are hidden.

The text is in the `font`, in the `color`. If the `color` is `nothing`, each label is in the color of its point.

If the `background_color` is specified, it fills the box of each label. If the `border` has a `style`, it is drawn
around the box. The `line` connects each label to its point, up to the point's edge. If its `color` is `nothing`, each
line is in the color of its point. If its `style` is `nothing`, no line is drawn. The `border` and the `line` can only
be solid, and their `is_filled` must not be set.

The labels are drawn over the plot. Unlike the points, they are not hidden by clicking on a legend.
"""
@kwdef mutable struct LabelsConfiguration <: Validated
    font::FontConfiguration = FontConfiguration(; size = 12, is_bold = true)
    color::Maybe{String} = "black"
    background_color::Maybe{String} = nothing
    border::LineConfiguration = LineConfiguration(; style = nothing)
    line::LineConfiguration = LineConfiguration(; width = 1, color = "grey")
end

function Common.visit_graph_parts(visitor::Function, part::LabelsConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, labels_configuration::LabelsConfiguration)::Nothing
    validate_field(context, "font", labels_configuration.font)
    if labels_configuration.color !== nothing
        validate_in(context, "color") do
            validate_is_color(context, labels_configuration.color)
            return nothing
        end
    end
    if labels_configuration.background_color !== nothing
        validate_in(context, "background_color") do
            validate_is_color(context, labels_configuration.background_color)
            return nothing
        end
    end
    for (field, line_configuration) in (("border", labels_configuration.border), ("line", labels_configuration.line))
        validate_field(context, field, line_configuration)
        if !(line_configuration.style in (nothing, SolidLine))
            throw(ArgumentError("unsupported $(location(context)).$(field).style: $(line_configuration.style)"))
        end
        if line_configuration.is_filled
            throw(ArgumentError("can't specify $(location(context)).$(field).is_filled"))
        end
    end
    return nothing
end

"""
    @kwdef mutable struct PointsGraphConfiguration <: AbstractGraphConfiguration
        figure::FigureConfiguration = FigureConfiguration()
        x_axis::AxisConfiguration = AxisConfiguration(; position = MinimumPosition)
        y_axis::AxisConfiguration = AxisConfiguration(; position = MinimumPosition)
        same_scale::Bool = false
        points::ScattersConfiguration = ScattersConfiguration()
        points_title::Maybe{String} = nothing
        labels::LabelsConfiguration = LabelsConfiguration()
        borders::ScattersConfiguration = ScattersConfiguration(; sizes = SizesConfiguration(; smallest = 2, span = 8))
        edges::ScattersConfiguration = ScattersConfiguration(; sizes = SizesConfiguration(; smallest = 2, span = 8))
        edges_style::LineStyle = SolidLine
        edges_over_points::Bool = true
        vertical_bands::BandsConfiguration = BandsConfiguration()
        horizontal_bands::BandsConfiguration = BandsConfiguration()
        diagonal_bands::BandsConfiguration = BandsConfiguration()
    end

Configure a graph for showing a scatter of points and/or edges.

The `points_title` (if any) titles the names of the points in their hovers, as `title: name`.

The `labels` configure how the labels of the points are shown (see [`LabelsConfiguration`](@ref)).

The sizes of the `borders` and of the `edges` are 2 to 10 pixels by default, which is the most the legend of their sizes
can draw.

If `edges_over_points` is set, the edges will be plotted above the points; otherwise, the points will be plotted above
the edges. Edges are plotted using the `edges_style` unless the styles are specified in the data.

The `borders` is used if the [`PointsGraphData`](@ref) contains the `borders` colors, sizes and/or mask, or if the
`borders` specifies a `fixed` color or size. This allows displaying some additional data per point.

Using the `vertical_bands`, `horizontal_bands` and/or `diagonal_bands` you can partition the graph into regions. The
`diagonal_bands` can only be used if both axes are linear or both axes are in (the same) log scale, and both axes have
the same `percent`. They are parallel to
the X = Y line. For linear axes, the offset is additive, (Y = X + offset). For log scale axes, the offset is
multiplicative (Y = X * offset), and the offset must be positive. The offset is in the data's units, as given before a
`percent` scales them. This is a rare case where we must break orthogonality between flags, as switching between linear
and log scales must be accompanied by patching the diagonal band offsets to match.

If `same_scale` is set, one unit has the same length on both axes, also when the figure is resized interactively. Plotly
keeps it by widening the range of an axis without an explicit range (only its computed side, if one bound is given), or
else by shrinking the plot area along an axis with an explicit range (wasting space to the left, or at the bottom). If
both axes have explicit ranges and the figure's `size` gives both a width and a height, the plot area is laid out at its
final size instead, so the space is wasted to the right of the legends and color scales, or at the bottom. An HTML page
of the graph (see [`graph_to_html`](@ref)) does the same whatever its width. With explicit ranges on both axes, the
part of the plot area which the data is drawn in must be at least the `minimal_net_data_size` (see
[`FigureConfiguration`](@ref)). Like `diagonal_bands`, `same_scale` requires both axes to have the same `log_base` and
`percent`.

A point outside an explicit `minimum` or `maximum` of an axis is drawn at the edge, as an arrow pointing toward its real
place.

The points at the extreme values aren't clipped by the plot's border: they extend past it, and the margins grow to hold
them. The arrow of a point outside an explicit range ends at the plot's border, inside the plot.

Both axes are positioned (see [`AxisConfiguration`](@ref)). By default, the line of each axis is at the minimum of
the other axis' values.

!!! note

    There is no `legend` here. Instead you probably want to show the `legend` of the colors and/or sizes of the
    `points`, `borders` and/or `edges`. There's no way to create a legend for edge styles.

!!! note

    Continuous colors for edges are not implemented due to the difficulty of getting Plotly to render them, and given
    we didn't find (m)any use cases for them.
"""
@kwdef mutable struct PointsGraphConfiguration <: AbstractGraphConfiguration
    figure::FigureConfiguration = FigureConfiguration()
    x_axis::AxisConfiguration = AxisConfiguration(; position = MinimumPosition)
    y_axis::AxisConfiguration = AxisConfiguration(; position = MinimumPosition)
    same_scale::Bool = false
    points::ScattersConfiguration = ScattersConfiguration()
    points_title::Maybe{String} = nothing
    labels::LabelsConfiguration = LabelsConfiguration()
    borders::ScattersConfiguration = ScattersConfiguration(; sizes = SizesConfiguration(; smallest = 2, span = 8))
    edges::ScattersConfiguration = ScattersConfiguration(; sizes = SizesConfiguration(; smallest = 2, span = 8))
    edges_style::LineStyle = SolidLine
    edges_over_points::Bool = true
    vertical_bands::BandsConfiguration = BandsConfiguration()
    horizontal_bands::BandsConfiguration = BandsConfiguration()
    diagonal_bands::BandsConfiguration = BandsConfiguration()
end

function Common.visit_graph_parts(visitor::Function, part::PointsGraphConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, configuration::PointsGraphConfiguration)::Nothing
    validate_field(context, "figure", configuration.figure)
    validate_field(context, "x_axis", configuration.x_axis)
    validate_axis_fields(context, configuration, "x_axis")
    validate_field(context, "y_axis", configuration.y_axis)
    validate_axis_fields(context, configuration, "y_axis")
    validate_field(context, "points", configuration.points)
    validate_field(context, "labels", configuration.labels)
    validate_field(context, "borders", configuration.borders)
    validate_field(context, "edges", configuration.edges)
    validate_field(context, "vertical_bands", configuration.vertical_bands, configuration.x_axis)
    validate_field(context, "horizontal_bands", configuration.horizontal_bands, configuration.y_axis)
    validate_field(context, "diagonal_bands", configuration.diagonal_bands, configuration.x_axis)

    if configuration.edges.colors.palette isa ContinuousColors || configuration.edges.colors.palette isa AbstractString
        throw(ArgumentError("continuous colors for edges are not implemented"))
    end

    if configuration.diagonal_bands.low.offset !== nothing ||
       configuration.diagonal_bands.middle.offset !== nothing ||
       configuration.diagonal_bands.high.offset !== nothing
        validate_matching_scales("diagonal bands require", configuration.x_axis, configuration.y_axis)
    end

    if configuration.same_scale
        validate_matching_scales("same_scale requires", configuration.x_axis, configuration.y_axis)
    end

    return nothing
end

# Throw unless the `x_axis` and `y_axis` have the same `log_base` and `percent`, which the `feature` (e.g. "diagonal
# bands require") needs.
function validate_matching_scales(
    feature::AbstractString,
    x_axis::AxisConfiguration,
    y_axis::AxisConfiguration,
)::Nothing
    if x_axis.scale.log_base != y_axis.scale.log_base
        throw(ArgumentError("$(feature) graph.configuration.(x_axis.scale.log_base == y_axis.scale.log_base)"))
    end
    if x_axis.scale.percent != y_axis.scale.percent
        throw(ArgumentError("$(feature) graph.configuration.(x_axis.scale.percent == y_axis.scale.percent)"))
    end
    return nothing
end

"""
    @kwdef mutable struct PointsData
        colors::VectorValuesData = VectorValuesData()
        sizes::VectorValuesData = VectorValuesData()
        entities::VectorEntitiesData = VectorEntitiesData()
        label_directions::Maybe{AbstractVector{<:Maybe{LabelDirection}}} = nothing
    end

The per-point data of a [`PointsGraphData`](@ref), other than the coordinates: the `colors` and `sizes` values, and the
names, hovers, mask and order of the points (`entities`). The order is the order the points are drawn in. It mirrors
the `points` of the [`PointsGraphConfiguration`](@ref).

The `label_directions` give the points shown with a label (see [`LabelsConfiguration`](@ref)). Each is the general
direction of the label of its point (see [`LabelDirection`](@ref)), or `nothing` for no label. The label is the point's
name, so specifying any direction requires the names. Hidden points have no labels.

In the rendered figure, the points may be split between several traces (e.g., one per category of colors). Each trace
holds the (1-based) index of the entity of each of its points in its `customdata`. This allows mapping a selection in an
interactive figure back to the entities.
"""
@kwdef mutable struct PointsData
    colors::VectorValuesData = VectorValuesData()
    sizes::VectorValuesData = VectorValuesData()
    entities::VectorEntitiesData = VectorEntitiesData()
    label_directions::Maybe{AbstractVector{<:Maybe{LabelDirection}}} = nothing
end

function Common.visit_graph_parts(visitor::Function, part::PointsData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

"""
    @kwdef mutable struct BordersData
        colors::VectorValuesData = VectorValuesData()
        sizes::VectorValuesData = VectorValuesData()
        mask::Maybe{Union{AbstractVector{Bool}, BitVector}} = nothing
    end

The per-point data of the borders of a [`PointsGraphData`](@ref): the `colors` and `sizes` values, and the `mask` of
the borders. Borders share the hovers and order of the points. It mirrors the `borders` of the
[`PointsGraphConfiguration`](@ref).
"""
@kwdef mutable struct BordersData
    colors::VectorValuesData = VectorValuesData()
    sizes::VectorValuesData = VectorValuesData()
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}} = nothing
end

function Common.visit_graph_parts(visitor::Function, part::BordersData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

"""
    @kwdef mutable struct EdgesData
        points::Maybe{AbstractVector{<:Tuple{Integer, Integer}}} = nothing
        colors::VectorValuesData = VectorValuesData()
        sizes::VectorValuesData = VectorValuesData()
        styles::Maybe{AbstractVector{LineStyle}} = nothing
        entities::VectorEntitiesData = VectorEntitiesData()
    end

The edges of a [`PointsGraphData`](@ref): straight lines between pairs of `points` (given by their indices). The
`colors` and `sizes` (widths) override the `edges`, and the `styles` override the `edges_style`, of the
[`PointsGraphConfiguration`](@ref) per edge. The `entities` hold the names, mask and order of the edges; the order is
the order the edges are drawn in. The hovers of the edges are ignored. Plotly hovers an edge only at its ends, where its
points hide it.

!!! note

    Continuous colors for edges are not implemented due to the difficulty of getting Plotly to render them, and given
    we didn't find (m)any use cases for them.
"""
@kwdef mutable struct EdgesData
    points::Maybe{AbstractVector{<:Tuple{Integer, Integer}}} = nothing
    colors::VectorValuesData = VectorValuesData()
    sizes::VectorValuesData = VectorValuesData()
    styles::Maybe{AbstractVector{LineStyle}} = nothing
    entities::VectorEntitiesData = VectorEntitiesData()
end

function Common.visit_graph_parts(visitor::Function, part::EdgesData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

"""
    @kwdef mutable struct SelectionData
        box::Maybe{Tuple{Float32, Float32, Float32, Float32}} = nothing
        polygon::Maybe{Vector{Tuple{Float32, Float32}}} = nothing
    end

The selection of a [`PointsGraphData`](@ref): an area of the graph. The area is either a `box` (the minimal X, maximal
X, minimal Y and maximal Y), or a `polygon` (the X and Y of each of its vertices), but not both. The coordinates are in
the same units as the `x` and `y` data, like the offsets of [`BandsData`](@ref).

The area is rendered as a Plotly selection, so Plotly draws its outline and highlights the points inside it. A polygon's
edges are straight lines in the drawn graph, which they wouldn't be in the original units if an axis is in log scale.

Selecting points in an interactive figure does not change this field; the new selection is available through the
interactive figure's own API (e.g., Plotly's `FigureWidget.on_selection`).
"""
@kwdef mutable struct SelectionData
    box::Maybe{Tuple{Float32, Float32, Float32, Float32}} = nothing
    polygon::Maybe{Vector{Tuple{Float32, Float32}}} = nothing
end

function Common.visit_graph_parts(visitor::Function, part::SelectionData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

"""
    @kwdef mutable struct PointsGraphData <: AbstractGraphData
        figure_title::Maybe{String} = nothing
        x::VectorValuesData = VectorValuesData()
        y::VectorValuesData = VectorValuesData()
        points::PointsData = PointsData()
        borders::BordersData = BordersData()
        edges::EdgesData = EdgesData()
        vertical_bands::BandsData = BandsData()
        horizontal_bands::BandsData = BandsData()
        diagonal_bands::BandsData = BandsData()
        selection::SelectionData = SelectionData()
    end

The data for a scatter graph of points.

The `x` and `y` values are required, numeric, and of the same size (the number of points); their titles are the axis
titles. If specified, the `points` and `borders` colors and sizes values must also be of the same size, as must the
hovers and masks. Colors can be explicit color names if no `palette` is specified in the configuration; otherwise, they
are either numeric values or category names depending on the type of palette specified. Sizes are the diameter in
pixels (1/96th of an inch); border sizes are added to the point sizes. The colors titles are used for the legends, if
the `legend` of the relevant colors configuration is shown (you can't show it if the colors data contains explicit
color names). Similarly, the sizes titles are used for the legends of sizes, if the `legend` of the relevant sizes
configuration is shown.

The `edges` draw straight lines between pairs of points; see [`EdgesData`](@ref).

The `selection` marks an area of the graph and the points inside it; see [`SelectionData`](@ref).

The masks of the points, borders and edges allow disabling an arbitrary subset of them. This is often more convenient
than excluding the data from the arrays. This is also useful for defining points which are only used to draw edges
between them and aren't drawn as actual points. The properties of excluded entities, other than their coordinates, are
ignored (e.g., the colors of masked points need not be valid color names). Numeric values are the exception: they must
be finite whether the entity is drawn or not.

If the points and/or edges `order` is specified, we reorder the points and/or edges accordingly. This allows
controlling which points and/or edges will appear on top of the others. Due to Plotly limitations, when using
categorical colors, all the points (or edges) of one category must all be either above or below all the points of each
other category. We therefore compute an overall priority for each category as the mean reordered index of all the points
(or edges) of that category, and reorder the categories based on that.
"""
@kwdef mutable struct PointsGraphData <: AbstractGraphData
    figure_title::Maybe{String} = nothing
    x::VectorValuesData = VectorValuesData()
    y::VectorValuesData = VectorValuesData()
    points::PointsData = PointsData()
    borders::BordersData = BordersData()
    edges::EdgesData = EdgesData()
    vertical_bands::BandsData = BandsData()
    horizontal_bands::BandsData = BandsData()
    diagonal_bands::BandsData = BandsData()
    selection::SelectionData = SelectionData()
end

function Common.visit_graph_parts(visitor::Function, part::PointsGraphData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, data::PointsGraphData)::Nothing
    validate_numeric_values(context, "x.vector", data.x.vector; is_required = true)
    validate_numeric_values(context, "y.vector", data.y.vector; is_required = true)
    validate_numeric_values(context, "points.sizes.vector", data.points.sizes.vector)
    validate_numeric_values(context, "borders.sizes.vector", data.borders.sizes.vector)
    validate_numeric_values(context, "edges.sizes.vector", data.edges.sizes.vector)

    xs = data.x.vector
    @assert xs !== nothing
    validate_vector_is_not_empty(context, "x.vector", xs)
    n_points = Core.invokelatest(vector_length, xs)::Int

    validate_vector_length(context, "y.vector", data.y.vector, "x.vector", n_points)

    points = data.points
    validate_vector_is_finite(context, "points.colors.vector", points.colors.vector)
    validate_vector_length(context, "points.colors.vector", points.colors.vector, "x.vector", n_points)
    validate_vector_length(context, "points.sizes.vector", points.sizes.vector, "x.vector", n_points)
    validate_hover_lines_length(context, "points.entities", points.entities.hover_lines, "x.vector", n_points)
    validate_vector_length(context, "points.entities.mask", points.entities.mask, "x.vector", n_points)
    validate_mask_is_not_empty(context, "points.entities.mask", points.entities.mask)
    validate_entities_order(context, "points.entities", points.entities, "x.vector", n_points; is_ordered = true)
    validate_vector_length(context, "points.label_directions", points.label_directions, "x.vector", n_points)
    label_directions = points.label_directions
    if label_directions !== nothing && points.entities.names === nothing && any(!isnothing, label_directions)
        throw(
            ArgumentError(
                "can't specify $(location(context)).points.label_directions\n" *
                "w/o $(location(context)).points.entities.names",
            ),
        )
    end

    borders = data.borders
    validate_vector_is_finite(context, "borders.colors.vector", borders.colors.vector)
    validate_vector_length(context, "borders.colors.vector", borders.colors.vector, "x.vector", n_points)
    validate_vector_length(context, "borders.sizes.vector", borders.sizes.vector, "x.vector", n_points)
    validate_vector_length(context, "borders.mask", borders.mask, "x.vector", n_points)

    edges = data.edges
    if edges.points === nothing
        n_edges = 0
    else
        n_edges = length(edges.points)
    end
    validate_vector_length(context, "edges.colors.vector", edges.colors.vector, "edges.points", n_edges)
    validate_vector_length(context, "edges.sizes.vector", edges.sizes.vector, "edges.points", n_edges)
    validate_vector_length(context, "edges.styles", edges.styles, "edges.points", n_edges)
    validate_hover_lines_length(context, "edges.entities", edges.entities.hover_lines, "edges.points", n_edges)
    validate_vector_length(context, "edges.entities.mask", edges.entities.mask, "edges.points", n_edges)
    validate_entities_order(context, "edges.entities", edges.entities, "edges.points", n_edges; is_ordered = true)

    if edges.colors.vector isa AbstractArray{<:Real}
        throw(ArgumentError("continuous colors for edges are not implemented"))
    end

    validate_vector_entries(context, "edges.points", edges.points, edges.entities.mask) do _, (from_point, to_point)
        for (field, value) in (("from_point", from_point), ("to_point", to_point))
            validate_in(context, field) do
                validate_is_at_least(context, value, 1)
                validate_is_at_most(context, value, n_points)
                return nothing
            end
        end
    end

    validate_in(context, "selection") do
        return validate_selection(context, data.selection)
    end

    return nothing
end

# A selection is a box or a polygon (not both), with finite coordinates, a box's limits in order, and a polygon of at
# least three vertices.
function validate_selection(context::ValidationContext, selection::SelectionData)::Nothing
    box = selection.box
    polygon = selection.polygon

    if box !== nothing && polygon !== nothing
        throw(ArgumentError("can't specify both $(location(context)).box\n" * "and $(location(context)).polygon"))
    end

    if box !== nothing
        validate_in(context, "box") do
            for (index, value) in enumerate(box)
                validate_in(context, index) do
                    return validate_is_finite(context, value)
                end
            end
            for (low_index, high_index) in ((1, 2), (3, 4))
                if box[low_index] > box[high_index]
                    throw(
                        ArgumentError(
                            "range low limit $(location(context))[$(low_index)]: $(box[low_index])\n" *
                            "is above high limit $(location(context))[$(high_index)]: $(box[high_index])",
                        ),
                    )
                end
            end
            return nothing
        end
    end

    if polygon !== nothing
        validate_in(context, "polygon") do
            if length(polygon) < 3
                throw(ArgumentError("too few vertices in $(location(context)): $(length(polygon))\nis not at least: 3"))
            end
            for (index, (x, y)) in enumerate(polygon)
                validate_in(context, index) do
                    validate_is_finite(context, x)
                    validate_is_finite(context, y)
                    return nothing
                end
            end
            return nothing
        end
    end

    return nothing
end

"""
A graph visualizing scattered points (possibly with edges between them). See [`PointsGraphData`](@ref) and
[`PointsGraphConfiguration`](@ref).
"""
const PointsGraph = Graph{PointsGraphData, PointsGraphConfiguration}

"""
    function points_graph(;
        [figure_title::Maybe{AbstractString} = nothing,
        x::VectorValuesData = VectorValuesData(),
        y::VectorValuesData = VectorValuesData(),
        points::PointsData = PointsData(),
        borders::BordersData = BordersData(),
        edges::EdgesData = EdgesData(),
        vertical_bands::BandsData = BandsData(),
        horizontal_bands::BandsData = BandsData(),
        diagonal_bands::BandsData = BandsData(),
        selection::SelectionData = SelectionData(),
        configuration::PointsGraphConfiguration = PointsGraphConfiguration()]
    )::PointsGraph

Create a [`PointsGraph`](@ref) by initializing only the [`PointsGraphData`](@ref) fields (with an optional
[`PointsGraphConfiguration`](@ref)).
"""
function points_graph(;
    figure_title::Maybe{AbstractString} = nothing,
    x::VectorValuesData = VectorValuesData(),
    y::VectorValuesData = VectorValuesData(),
    points::PointsData = PointsData(),
    borders::BordersData = BordersData(),
    edges::EdgesData = EdgesData(),
    vertical_bands::BandsData = BandsData(),
    horizontal_bands::BandsData = BandsData(),
    diagonal_bands::BandsData = BandsData(),
    selection::SelectionData = SelectionData(),
    configuration::PointsGraphConfiguration = PointsGraphConfiguration(),
)::PointsGraph
    return PointsGraph(
        PointsGraphData(;
            figure_title,
            x,
            y,
            points,
            borders,
            edges,
            vertical_bands,
            horizontal_bands,
            diagonal_bands,
            selection,
        ),
        configuration,
    )
end

function Common.validate_graph(graph::PointsGraph)::Nothing
    validate_values(
        ValidationContext(["graph.data.x.vector"]),
        numeric_values(graph.data.x),
        ValidationContext(["graph.configuration.x_axis"]),
        graph.configuration.x_axis,
    )

    validate_values(
        ValidationContext(["graph.data.y.vector"]),
        numeric_values(graph.data.y),
        ValidationContext(["graph.configuration.y_axis"]),
        graph.configuration.y_axis,
    )

    validate_colors(
        ValidationContext(["graph.data.points.colors.vector"]),
        graph.data.points.colors.vector,
        ValidationContext(["graph.configuration.points.colors"]),
        graph.configuration.points.colors,
        graph.data.points.entities.mask,
    )

    validate_colors(
        ValidationContext(["graph.data.borders.colors.vector"]),
        graph.data.borders.colors.vector,
        ValidationContext(["graph.configuration.borders.colors"]),
        graph.configuration.borders.colors,
        graph.data.borders.mask,
    )

    validate_colors(
        ValidationContext(["graph.data.edges.colors.vector"]),
        graph.data.edges.colors.vector,
        ValidationContext(["graph.configuration.edges.colors"]),
        graph.configuration.edges.colors,
        graph.data.edges.entities.mask,
    )

    for (name, sizes_data, sizes_configuration) in (
        ("points", graph.data.points.sizes, graph.configuration.points.sizes),
        ("borders", graph.data.borders.sizes, graph.configuration.borders.sizes),
        ("edges", graph.data.edges.sizes, graph.configuration.edges.sizes),
    )
        if sizes_configuration.legend.show && sizes_data.vector === nothing
            throw(
                ArgumentError(
                    "must specify graph.data.$(name).sizes.vector\n" *
                    "for graph.configuration.$(name).sizes.legend.show",
                ),
            )
        end
    end

    if graph.configuration.diagonal_bands.low.offset !== nothing ||
       graph.configuration.diagonal_bands.middle.offset !== nothing ||
       graph.configuration.diagonal_bands.high.offset !== nothing ||
       graph.data.diagonal_bands.low_offset !== nothing ||
       graph.data.diagonal_bands.middle_offset !== nothing ||
       graph.data.diagonal_bands.high_offset !== nothing
        validate_matching_scales("diagonal bands require", graph.configuration.x_axis, graph.configuration.y_axis)
    end

    validate_graph_bands(
        "vertical_bands",
        graph.configuration.vertical_bands,
        graph.data.vertical_bands,
        graph.configuration.x_axis,
    )
    validate_graph_bands(
        "horizontal_bands",
        graph.configuration.horizontal_bands,
        graph.data.horizontal_bands,
        graph.configuration.y_axis,
    )
    validate_graph_bands(
        "diagonal_bands",
        graph.configuration.diagonal_bands,
        graph.data.diagonal_bands,
        graph.configuration.x_axis,
    )

    validate_graph_selection(graph)

    return nothing
end

# Along a log scale axis, the coordinates of the selection plus the axis' log regularization must be above zero, the
# same as the points' coordinates.
function validate_graph_selection(graph::PointsGraph)::Nothing
    selection = graph.data.selection
    x_axis = ("graph.configuration.x_axis", graph.configuration.x_axis.scale)
    y_axis = ("graph.configuration.y_axis", graph.configuration.y_axis.scale)

    box = selection.box
    if box !== nothing
        for (index, value, (axis_location, scale)) in
            ((1, box[1], x_axis), (2, box[2], x_axis), (3, box[3], y_axis), (4, box[4], y_axis))
            validate_selection_coordinate("graph.data.selection.box[$(index)]", value, axis_location, scale)
        end
    end

    polygon = selection.polygon
    if polygon !== nothing
        for (index, (x, y)) in enumerate(polygon)
            validate_selection_coordinate("graph.data.selection.polygon[$(index)].x", x, x_axis...)
            validate_selection_coordinate("graph.data.selection.polygon[$(index)].y", y, y_axis...)
        end
    end

    return nothing
end

# Along a log scale axis, a coordinate plus the axis' log regularization must be above zero.
function validate_selection_coordinate(
    value_location::AbstractString,
    value::Real,
    axis_location::AbstractString,
    scale::ScaleConfiguration,
)::Nothing
    if scale.log_base !== nothing
        validate_is_above(
            ValidationContext(["($(value_location) + $(axis_location).scale.log_regularization)"]),
            value + scale.log_regularization,
            0,
        )
    end
    return nothing
end

# Whether (and how) a value was clamped into the axis' explicit range.
@enum Clamping NotClamped ClampedToMinimum ClampedToMaximum

@kwdef struct ScaledData
    scale_configuration::ScaleConfiguration
    values::AbstractVector{<:Real}
    range::Range
    clamping_per_value::Maybe{Vector{Clamping}} = nothing
end

# The scaled values of an axis, and their range (which covers the hidden values too, unless the axis says otherwise).
function scaled_data(
    axis_configuration::AxisConfiguration,
    values::AbstractVector{<:Real},
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}},
)::ScaledData
    scaled_values = scale_axis_values(axis_configuration.scale, values)
    ranged_values = range_values(axis_configuration.scale, scaled_values, mask)
    implicit_scaled_range = Range(; minimum = minimum(ranged_values), maximum = maximum(ranged_values))
    scaled_range = final_scaled_range(implicit_scaled_range, axis_configuration)
    explicit_minimum = axis_configuration.scale.minimum
    explicit_maximum = axis_configuration.scale.maximum
    clamping_per_value = Clamping[
        if explicit_minimum !== nothing && value < explicit_minimum
            ClampedToMinimum
        elseif explicit_maximum !== nothing && value > explicit_maximum
            ClampedToMaximum
        else
            NotClamped
        end for value in values
    ]
    return ScaledData(;
        scale_configuration = axis_configuration.scale,
        values = scaled_values,
        range = scaled_range,
        clamping_per_value,
    )
end

# The angle (degrees, clockwise from up) of the arrow of a point clamped by its `x_clamping` and/or `y_clamping`.
function clamped_arrow_angle(x_clamping::Clamping, y_clamping::Clamping)::Float32  # ONLY SEEMS UNTESTED
    function direction(clamping::Clamping)::Float32
        if clamping == ClampedToMinimum
            return -1
        elseif clamping == ClampedToMaximum
            return 1
        else
            return 0
        end
    end
    return atand(direction(x_clamping), direction(y_clamping))
end

# The Plotly coordinates of (some of) the scaled values.
function plotly_values(scaled_data::ScaledData, values::AbstractVector{<:Real})::AbstractVector{<:Real}
    return plotly_axis_values(scaled_data.scale_configuration, values; is_plotly_log = true)
end

@kwdef mutable struct ConfiguredScatters
    colors::ConfiguredColors
    show_in_legend::Bool
    legend_labels::Vector{String}
    legend::Maybe{String} = nothing
    legend_group::String
    pixel_size::Maybe{Float32}
    pixel_sizes::Maybe{Vector{Float32}}
    sizes_title::Maybe{String}
    sizes_legend_entries::Maybe{Vector{SizesLegendEntry}}
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}}
    order::Maybe{AbstractVector{<:Integer}}
    outline_width::Float32
    outline_color::String
end

# Plotly's default size of a marker (in pixels), when its size isn't set.
const PLOTLY_MARKER_SIZE = 6

# The markers of a scatter graph, which may extend past the plot's border: the scaled `xs` and `ys` of each marker (`ys`
# is `nothing` when Plotly stacks the values), and its `radii` in pixels.
@kwdef struct ScatterMarkers
    xs::Vector{Float32}
    ys::Maybe{Vector{Float32}}
    radii::Vector{Float32}
end

# The size in pixels of the `index`-th of the `configured` scatters.
function configured_pixel_size(configured::ConfiguredScatters, index::Integer)::Float32
    pixel_size = configured.pixel_size
    if pixel_size !== nothing
        return pixel_size
    else
        pixel_sizes = configured.pixel_sizes
        @assert pixel_sizes !== nothing
        return pixel_sizes[index]
    end
end

# The markers of the shown points of a points graph, which are as large as their borders, if `configured_borders` are
# drawn. A clamped point is an arrow whose tip is at the plot's border, so it doesn't extend past it.
function points_markers(;
    scaled_points_xs::ScaledData,
    scaled_points_ys::ScaledData,
    configured_points::ConfiguredScatters,
    configured_borders::Maybe{ConfiguredScatters},
)::ScatterMarkers
    x_clampings = scaled_points_xs.clamping_per_value
    y_clampings = scaled_points_ys.clamping_per_value
    @assert x_clampings !== nothing && y_clampings !== nothing
    markers = ScatterMarkers(; xs = Float32[], ys = Float32[], radii = Float32[])
    push_shown_markers!(
        markers,
        scaled_points_xs.values,
        scaled_points_ys.values,
        x_clampings,
        y_clampings,
        configured_points,
        configured_borders,
    )
    return markers
end

# Push the markers of the shown, unclamped points to `markers`. A function barrier for the types of the `xs` and `ys`.
function push_shown_markers!(
    markers::ScatterMarkers,
    xs::AbstractVector{<:Real},
    ys::AbstractVector{<:Real},
    x_clampings::Vector{Clamping},
    y_clampings::Vector{Clamping},
    configured_points::ConfiguredScatters,
    configured_borders::Maybe{ConfiguredScatters},
)::Nothing
    markers_ys = markers.ys
    @assert markers_ys !== nothing
    for index in eachindex(xs)
        if prefer_data(configured_points.mask, index, true) &&
           x_clampings[index] == NotClamped &&
           y_clampings[index] == NotClamped
            push!(markers.xs, xs[index])
            push!(markers_ys, ys[index])
            push!(markers.radii, point_marker_radius(configured_points, configured_borders, index))
        end
    end
    return nothing
end

# The radius (in pixels) of the marker of the `index`-th point, which is as large as its border, if `configured_borders`
# are drawn. An outline is centered on the marker's edge, so half of it is outside the marker.
function point_marker_radius(
    configured_points::ConfiguredScatters,
    configured_borders::Maybe{ConfiguredScatters},
    index::Integer,
)::Float32
    radius = (configured_pixel_size(configured_points, index) + configured_points.outline_width) / 2
    if configured_borders !== nothing && prefer_data(configured_borders.mask, index, true)
        border_radius = (configured_pixel_size(configured_borders, index) + configured_borders.outline_width) / 2
        radius = max(radius, border_radius)
    end
    return radius
end

# The markers of the shown points of a line, of the `points_size` (or Plotly's default). When Plotly stacks the lines
# (`is_stacked`), the y of each marker isn't known.
function line_markers(;
    shown_points_xs::AbstractVector{<:Maybe{Real}},
    shown_points_ys::AbstractVector{<:Maybe{Real}},
    points_size::Maybe{Real},
    is_stacked::Bool = false,
)::ScatterMarkers
    radius = Float32(something(points_size, PLOTLY_MARKER_SIZE) / 2)::Float32
    indices = Int[index for index in eachindex(shown_points_xs) if shown_points_xs[index] !== nothing]
    return ScatterMarkers(;
        xs = Float32[shown_points_xs[index] for index in indices],
        ys = is_stacked ? nothing : Float32[shown_points_ys[index] for index in indices],
        radii = fill(radius, length(indices)),
    )
end

function configured_scatters(;
    legend_group::AbstractString,
    scatters_configuration::ScattersConfiguration,
    colors_title::Maybe{AbstractString},
    colors_values::Maybe{Union{AbstractVector{<:Real}, AbstractVector{<:AbstractString}}},
    next_colors_scale_index::AbstractVector{<:Integer},
    sizes_title::Maybe{AbstractString},
    size_values::Maybe{AbstractVector{<:Real}},
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}},
    order::Maybe{AbstractVector{<:Integer}},
    is_unsized_middle::Bool = false,
)::ConfiguredScatters
    colors = configured_colors(;
        colors_configuration = scatters_configuration.colors,
        colors_title,
        colors_values,
        next_colors_scale_index,
        mask,
    )

    pixel_size = scatters_configuration.sizes.fixed
    if pixel_size === nothing
        pixel_sizes = scale_size_values(scatters_configuration.sizes, size_values, mask)
        if pixel_sizes === nothing
            # Without size data, points are drawn in the middle of their range of sizes, and borders and edges at its
            # smallest.
            pixel_size = scatters_configuration.sizes.smallest
            if is_unsized_middle
                pixel_size += scatters_configuration.sizes.span / 2
            end
        end
    else
        pixel_sizes = nothing
    end

    if scatters_configuration.sizes.legend.show
        @assert size_values !== nothing
        sizes_legend = sizes_legend_entries(scatters_configuration.sizes, size_values, mask)
    else
        sizes_legend = nothing
    end

    # The categorical legend has an entry per category of the shown scatters except the empty one, so it may have none.
    if colors_values isa AbstractVector{<:AbstractString} &&
       scatters_configuration.colors.legend.show &&
       (
           scatters_configuration.colors.palette isa CategoricalColors ||
           scatters_configuration.colors.palette isa AutomaticColors
       )
        legend_labels = Core.invokelatest(shown_categories, colors_values, mask)::Vector{String}
    else
        legend_labels = String[]
    end
    show_in_legend = !isempty(legend_labels)

    return ConfiguredScatters(;
        colors,
        show_in_legend,
        legend_labels,
        legend_group,
        pixel_size,
        pixel_sizes,
        sizes_title,
        sizes_legend_entries = sizes_legend,
        mask,
        order,
        scatters_configuration.outline_width,
        scatters_configuration.outline_color,
    )
end

# The categories of the shown scatters (per the `mask`), except the empty one, in order of appearance.
function shown_categories(
    colors_values::AbstractVector{<:AbstractString},
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}},
)::Vector{String}
    return unique(
        String[
            String(colors_values[index]) for
            index in eachindex(colors_values) if prefer_data(mask, index, true) && !isempty(colors_values[index])
        ],
    )
end

# Render the selection (if any) as a Plotly selection, which draws its outline and highlights the points inside it. Its
# coordinates are converted the same way as those of the bands.
function set_layout_selection!(layout::Layout, graph::PointsGraph)::Nothing
    x_scale = graph.configuration.x_axis.scale
    y_scale = graph.configuration.y_axis.scale

    function plotly_x(x::Real)::Real
        return plotly_axis_value(x_scale, scale_axis_value(x_scale, x); is_plotly_log = true)
    end

    function plotly_y(y::Real)::Real
        return plotly_axis_value(y_scale, scale_axis_value(y_scale, y); is_plotly_log = true)
    end

    box = graph.data.selection.box
    polygon = graph.data.selection.polygon
    if box !== nothing
        x_minimum, x_maximum, y_minimum, y_maximum = box
        layout[:selections] = [
            Dict(
                :type => "rect",
                :xref => "x",
                :yref => "y",
                :x0 => plotly_x(x_minimum),
                :x1 => plotly_x(x_maximum),
                :y0 => plotly_y(y_minimum),
                :y1 => plotly_y(y_maximum),
            ),
        ]
    elseif polygon !== nothing
        path = "M " * join(String["$(plotly_x(x)),$(plotly_y(y))" for (x, y) in polygon], " L ") * " Z"
        layout[:selections] = [Dict(:type => "path", :xref => "x", :yref => "y", :path => path)]
    end

    return nothing
end

function Common.graph_to_figure(graph::PointsGraph; kind::FigureKind = PlainFigure)::PlotlyFigure
    validate(ValidationContext(["graph"]), graph)

    traces = Vector{GenericTrace}()

    points_xs = numeric_values(graph.data.x)
    points_ys = numeric_values(graph.data.y)
    @assert points_xs !== nothing
    @assert points_ys !== nothing
    points = graph.data.points
    scaled_points_xs = scaled_data(graph.configuration.x_axis, points_xs, points.entities.mask)
    scaled_points_ys = scaled_data(graph.configuration.y_axis, points_ys, points.entities.mask)

    next_colors_scale_index = [1]

    configured_points = configured_scatters(;
        legend_group = "Points",
        scatters_configuration = graph.configuration.points,
        colors_title = prefer_data(points.colors.title, graph.configuration.points.colors.title),
        colors_values = points.colors.vector,
        next_colors_scale_index,
        sizes_title = prefer_data(points.sizes.title, graph.configuration.points.sizes.title),
        size_values = numeric_values(points.sizes),
        mask = points.entities.mask,
        order = points.entities.order,
        is_unsized_middle = true,
    )

    borders = graph.data.borders
    configured_borders = configured_scatters(;
        legend_group = "Borders",
        scatters_configuration = graph.configuration.borders,
        colors_title = prefer_data(borders.colors.title, graph.configuration.borders.colors.title),
        colors_values = borders.colors.vector,
        next_colors_scale_index,
        sizes_title = prefer_data(borders.sizes.title, graph.configuration.borders.sizes.title),
        size_values = numeric_values(borders.sizes),
        mask = borders.mask,
        order = points.entities.order,
    )

    points_hovers = entities_hovers(points.entities; names_title = graph.configuration.points_title)

    add_pixel_sizes(configured_points, configured_borders)

    configured_edges = configured_scatters(;
        legend_group = "Edges",
        scatters_configuration = graph.configuration.edges,
        colors_title = prefer_data(graph.data.edges.colors.title, graph.configuration.edges.colors.title),
        colors_values = graph.data.edges.colors.vector,
        next_colors_scale_index,
        sizes_title = prefer_data(graph.data.edges.sizes.title, graph.configuration.edges.sizes.title),
        size_values = numeric_values(graph.data.edges.sizes),
        mask = graph.data.edges.entities.mask,
        order = graph.data.edges.entities.order,
    )

    # Each categorical colors legend is a Plotly legend of its own.
    n_legends = 0
    for configured in (configured_points, configured_borders, configured_edges)
        if configured.show_in_legend
            n_legends += 1
            configured.legend = plotly_legend(n_legends)
        end
    end

    # The number of the traces of the empty value of `AutomaticColors` so far (see `push_points_traces!`).
    n_empty_value_traces = [0]

    edges_points = graph.data.edges.points
    if edges_points !== nothing && !graph.configuration.edges_over_points
        push_edge_traces!(; traces, graph, scaled_points_xs, scaled_points_ys, configured_edges, n_empty_value_traces)
    end

    are_borders_drawn =
        borders.colors.vector !== nothing ||
        borders.sizes.vector !== nothing ||
        borders.mask !== nothing ||
        graph.configuration.borders.colors.fixed !== nothing ||
        graph.configuration.borders.sizes.fixed !== nothing
    if are_borders_drawn
        push_points_traces!(;
            traces,
            scaled_points_xs,
            scaled_points_ys,
            configured_points = configured_borders,
            points_hovers,
            n_empty_value_traces,
        )
    end

    # The color and the trace of each point are needed only for its label.
    label_directions = points.label_directions
    has_labels = label_directions !== nothing && any(direction -> direction !== nothing, label_directions)
    color_per_point = has_labels ? Vector{Maybe{String}}(nothing, vector_length(points_xs)) : nothing
    trace_per_point = has_labels ? fill(Int32(-1), vector_length(points_xs)) : nothing
    push_points_traces!(;
        traces,
        scaled_points_xs,
        scaled_points_ys,
        configured_points,
        points_hovers,
        n_empty_value_traces,
        color_per_point,
        trace_per_point,
    )

    if edges_points !== nothing && graph.configuration.edges_over_points
        push_edge_traces!(; traces, graph, scaled_points_xs, scaled_points_ys, configured_edges, n_empty_value_traces)
    end

    shapes = Shape[]

    push_vertical_bands_shapes(
        shapes,
        graph.configuration.x_axis,
        scaled_points_xs.range,
        graph.data.vertical_bands,
        graph.configuration.vertical_bands;
        is_plotly_log = true,
    )

    push_horizontal_bands_shapes(
        shapes,
        graph.configuration.y_axis,
        scaled_points_ys.range,
        graph.data.horizontal_bands,
        graph.configuration.horizontal_bands;
        is_plotly_log = true,
    )

    push_diagonal_bands_shapes(
        shapes,
        graph.configuration.x_axis,
        scaled_points_xs.range,
        scaled_points_ys.range,
        graph.data.diagonal_bands,
        graph.configuration.diagonal_bands;
        is_plotly_log = true,
    )

    has_hovers = points_hovers !== nothing
    has_legend = n_legends > 0
    markers = points_markers(;
        scaled_points_xs,
        scaled_points_ys,
        configured_points,
        configured_borders = are_borders_drawn ? configured_borders : nothing,
    )
    # The traces of the legends of sizes, which each pass of the layout makes anew; the last pass is the final one.
    sizes_legends_traces = Ref(GenericTrace[])
    # Each pass of the layout records its own pixel patches; the last pass is the final one.
    final_pixel_patches = Ref{Maybe{PixelPatches}}(nothing)
    # The plot's size in the last pass of the layout, which is the final one.
    final_plot_size = Ref{GenericSize{Float32}}()
    final_layout = finalize_layout(graph) do graph, plot_size
        final_pixel_patches[] = kind === ScriptedFigure ? PixelPatches() : nothing
        sides_content = SidesContent(graph; plot_size)
        layout = scatters_layout(;
            graph,
            scaled_xs_range = scaled_points_xs.range,
            scaled_ys_range = scaled_points_ys.range,
            shapes,
            has_legend,
            has_hovers,
            sides_content,
            markers,
            is_scripted = kind === ScriptedFigure,
        )

        set_layout_selection!(layout, graph)

        # The side panel holds the categorical legends, then the color scales, then the legends of sizes.
        figure_configuration = graph.configuration.figure
        side_panel_items = SidePanelItem[]
        legend_index = 0
        for configured in (configured_points, configured_borders, configured_edges)
            if configured.legend !== nothing
                legend_index += 1
                set_layout_legend!(layout, legend_index; title = configured.colors.colors_title, is_data_legend = true)
                append!(
                    side_panel_items,
                    legend_side_panel_items(;
                        legend = configured.legend,
                        labels = configured.legend_labels,
                        title = configured.colors.colors_title,
                        legend_configuration = configured.colors.colors_configuration.legend,
                        default_order = CATEGORICAL_LEGEND_ORDER,
                        sides_content,
                    ),
                )
            end
        end

        for configured in (configured_points, configured_borders, configured_edges)
            if configured.colors.colors_scale_index !== nothing
                set_layout_colorscale!(;
                    layout,
                    colors_scale_index = configured.colors.colors_scale_index,
                    colors_configuration = configured.colors.colors_configuration,
                    scaled_colors_palette = configured.colors.scaled_colors_palette,
                    range = configured.colors.final_colors_range,
                    title = configured.colors.colors_title,
                    show_scale = configured.colors.show_scale,
                    side_panel_items,
                    sides_content,
                )
            end
        end

        # Each legend of sizes is a Plotly legend of its own, after the categorical ones.
        sizes_legends_traces[] = GenericTrace[]
        reference_pixel_size = prefer_data(configured_points.pixel_size, graph.configuration.points.sizes.smallest)
        for (kind, configured, sizes_configuration) in (
            (:points, configured_points, graph.configuration.points.sizes),
            (:borders, configured_borders, graph.configuration.borders.sizes),
            (:edges, configured_edges, graph.configuration.edges.sizes),
        )
            entries = configured.sizes_legend_entries
            if entries !== nothing
                legend_index += 1
                push_sizes_legend!(;
                    layout,
                    traces = sizes_legends_traces[],
                    configured,
                    kind,
                    reference_pixel_size,
                    legend_index,
                )
                append!(
                    side_panel_items,
                    legend_side_panel_items(;
                        legend = plotly_legend(legend_index),
                        labels = String[entry.label for entry in entries],
                        title = configured.sizes_title,
                        legend_configuration = sizes_configuration.legend,
                        default_order = SIZES_LEGEND_ORDER,
                        sides_content,
                    ),
                )
            end
        end

        place_side_panel!(
            layout,
            figure_configuration,
            side_panel_items;
            sides_content,
            pixel_patches = final_pixel_patches[],
        )
        set_layout_margins!(layout, figure_configuration, sides_content)
        fit_same_scale_domains!(layout, graph.configuration; plot_size, kind)
        final_plot_size[] = plot_size
        return layout
    end

    # The labels don't affect the margins, so they are placed once, in the final plot area.
    if color_per_point !== nothing
        names = points.entities.names
        @assert names !== nothing
        @assert label_directions !== nothing
        shown_xs_range, shown_ys_range =
            shown_ranges(graph.configuration, scaled_points_xs.range, scaled_points_ys.range)
        label_indices, placement_inputs = Core.invokelatest(
            point_labels_inputs;
            graph,
            scaled_xs = scaled_points_xs.values,
            scaled_ys = scaled_points_ys.values,
            names,
            label_directions,
            shown_xs_range,
            shown_ys_range,
            configured_points,
            configured_borders = are_borders_drawn ? configured_borders : nothing,
            markers,
            layout = final_layout,
            plot_size = final_plot_size[],
        )::Tuple{Vector{Int}, PointLabelsPlacement}
        ax_per_label, ay_per_label = place_point_labels(; placement_inputs...)
        if kind === ScriptedFigure
            @assert trace_per_point !== nothing
            Core.invokelatest(
                set_layout_point_labels_meta!,
                final_layout;
                graph,
                scaled_xs = scaled_points_xs.values,
                scaled_ys = scaled_points_ys.values,
                label_directions,
                label_indices,
                trace_per_point,
                markers,
                placement_inputs,
            )::Nothing
        end
        Core.invokelatest(
            push_point_labels_annotations!,
            final_layout;
            graph,
            scaled_xs = scaled_points_xs.values,
            scaled_ys = scaled_points_ys.values,
            names,
            label_indices,
            standoff_per_label = placement_inputs.standoff_per_label,
            ax_per_label,
            ay_per_label,
            color_per_label = point_label_colors(; configured_points, color_per_point, label_indices),
            hover_per_point = points_hovers,
        )::Nothing
    end

    set_layout_pixel_patches!(final_layout, final_pixel_patches[])
    set_layout_ui_revision!(final_layout, graph, kind)
    append!(traces, sizes_legends_traces[])
    return plotly_figure(traces, final_layout)
end

# The color of the symbols in the legend of sizes. It is neutral, since the sizes do not depend on the colors.
const SIZES_LEGEND_COLOR = "grey"

# The largest symbol, symbol outline and line which a Plotly legend draws, in pixels (hard-coded in plotly.js).
const PLOTLY_LEGEND_LARGEST_SYMBOL = 16
const PLOTLY_LEGEND_WIDEST_OUTLINE = 5
const PLOTLY_LEGEND_WIDEST_LINE = 10

# Push the traces and the Plotly legend (the `legend_index` one) of the legend of sizes of points, borders or edges (the
# `kind`). Each entry is a trace which is only shown in the legend. A point larger than the
# largest Plotly legend symbol is drawn as that symbol with an outline of its color. A border is shown as a ring around
# a point of the `reference_pixel_size`, the same way the borders are drawn: a white symbol with a grey outline. An edge
# is shown as a line of its width. Sizes beyond what a Plotly legend draws are shown at its limits.
function push_sizes_legend!(;
    layout::Layout,
    traces::AbstractVector{GenericTrace},
    configured::ConfiguredScatters,
    kind::Symbol,
    reference_pixel_size::Real,
    legend_index::Integer,
)::Nothing
    entries = configured.sizes_legend_entries
    @assert entries !== nothing
    legend = plotly_legend(legend_index)

    # The entries are in increasing order of size, so they are pushed in reverse, for the largest to be at the top.
    for entry in reverse(entries)
        if kind == :points
            symbol_size = min(entry.pixel_size, PLOTLY_LEGEND_LARGEST_SYMBOL)
            outline_width = clamp(entry.pixel_size - PLOTLY_LEGEND_LARGEST_SYMBOL, 0, PLOTLY_LEGEND_WIDEST_OUTLINE)
            entry_trace = Core.invokelatest(
                scatter;
                mode = "markers",
                marker_size = symbol_size,
                marker_color = SIZES_LEGEND_COLOR,
                marker_line_width = outline_width,
                marker_line_color = SIZES_LEGEND_COLOR,
            )::GenericTrace{Dict{Symbol, Any}}

        elseif kind == :borders
            # The outline is centered on the symbol's edge, so a ring of the border's width around the point is a symbol
            # half a border larger than the point, with an outline half a border wide.
            symbol_size = min(reference_pixel_size + entry.pixel_size / 2, PLOTLY_LEGEND_LARGEST_SYMBOL)
            outline_width = min(entry.pixel_size / 2, PLOTLY_LEGEND_WIDEST_OUTLINE)
            entry_trace = Core.invokelatest(
                scatter;
                mode = "markers",
                marker_size = symbol_size,
                marker_color = "white",
                marker_line_width = outline_width,
                marker_line_color = SIZES_LEGEND_COLOR,
            )::GenericTrace{Dict{Symbol, Any}}

        else
            @assert kind == :edges
            entry_trace = Core.invokelatest(
                scatter;
                mode = "lines",
                line_width = min(entry.pixel_size, PLOTLY_LEGEND_WIDEST_LINE),
                line_color = SIZES_LEGEND_COLOR,
            )::GenericTrace{Dict{Symbol, Any}}
        end

        # A single `missing` point (serialized as JSON `null`, unlike `nothing`, which is dropped) draws nothing, but
        # makes Plotly show the trace in the legend.
        entry_trace[:x] = [missing]
        entry_trace[:y] = [missing]
        entry_trace[:name] = entry.label
        entry_trace[:uid] = trace_uid("Sizes legend", String(kind), entry.label)
        entry_trace[:legend] = legend
        entry_trace[:showlegend] = true
        entry_trace[:hoverinfo] = "skip"
        push!(traces, entry_trace)
    end

    set_layout_legend!(layout, legend_index; title = configured.sizes_title, is_data_legend = false)
    layout[legend][:itemsizing] = "trace"
    layout[:showlegend] = true

    return nothing
end

function add_pixel_sizes(configured_points::ConfiguredScatters, configured_borders::ConfiguredScatters)::Nothing
    points_pixel_size = configured_points.pixel_size
    if points_pixel_size !== nothing
        @assert configured_points.pixel_sizes === nothing

        borders_pixel_size = configured_borders.pixel_size
        if borders_pixel_size !== nothing
            @assert configured_borders.pixel_sizes === nothing
            configured_borders.pixel_size = borders_pixel_size + points_pixel_size
        else
            @assert configured_borders.pixel_sizes !== nothing
            configured_borders.pixel_sizes .+= points_pixel_size  # NOJET
        end

    else
        @assert configured_points.pixel_sizes !== nothing

        if configured_borders.pixel_size !== nothing
            @assert configured_borders.pixel_sizes === nothing
            configured_borders.pixel_sizes = configured_borders.pixel_size .+ configured_points.pixel_sizes
            configured_borders.pixel_size = nothing
        else
            @assert configured_borders.pixel_sizes !== nothing
            configured_borders.pixel_sizes .+= configured_points.pixel_sizes
        end
    end

    return nothing
end

# Push the traces of the edges. The traces of the edges of the empty value of `AutomaticColors` are counted in the
# `n_empty_value_traces` (see `push_points_traces!`).
function push_edge_traces!(;
    traces::AbstractVector{GenericTrace},
    graph::PointsGraph,
    scaled_points_xs::ScaledData,
    scaled_points_ys::ScaledData,
    configured_edges::ConfiguredScatters,
    n_empty_value_traces::AbstractVector{<:Integer},
)::Nothing
    edges = graph.data.edges

    if configured_edges.show_in_legend
        edges_names = edges.colors.vector
    else
        edges_names = nothing
    end

    original_color_values = configured_edges.colors.original_color_values
    is_empty_value_per_edge =
        if configured_edges.colors.colors_configuration.palette isa AutomaticColors &&
           original_color_values isa AbstractVector{<:AbstractString}
            Core.invokelatest(is_empty_per_value, original_color_values)::Vector{Bool}
        else
            nothing
        end

    edges_points = edges.points
    @assert edges_points !== nothing
    seen_names = Set{AbstractString}()

    edges_indices = prefer_data(configured_edges.order, 1:length(edges_points))

    for edge_index in edges_indices
        from_point, to_point = edges_points[edge_index]
        if prefer_data(configured_edges.mask, edge_index, true)
            name = prefer_data(edges_names, edge_index, nothing)
            show_in_legend = configured_edges.show_in_legend

            if name === nothing
                legend_group = "Edges"
            else
                legend_group = "Edges $(name)"
                # The empty category has no legend entry.
                if isempty(name) || name in seen_names
                    show_in_legend = false
                else
                    push!(seen_names, name)
                end
            end

            edge_xs = plotly_values(
                scaled_points_xs,
                [scaled_points_xs.values[from_point], scaled_points_xs.values[to_point]],
            )
            edge_ys = plotly_values(
                scaled_points_ys,
                [scaled_points_ys.values[from_point], scaled_points_ys.values[to_point]],
            )
            edge_width = prefer_data(configured_edges.pixel_sizes, edge_index, configured_edges.pixel_size)::Float32

            # Plotly lines have no outline, so the outline is a wider solid line drawn just before the edge.
            if configured_edges.outline_width > 0
                push!(
                    traces,
                    Core.invokelatest(
                        scatter;
                        x = edge_xs,
                        y = edge_ys,
                        line_width = edge_width + 2 * configured_edges.outline_width,
                        line_color = configured_edges.outline_color,
                        mode = "lines",
                        legendgroup = legend_group,
                        showlegend = false,
                        uid = trace_uid("Edges", edge_index, "outline"),
                        hoverinfo = "skip",
                    )::GenericTrace{Dict{Symbol, Any}},
                )
            end

            edge_trace = Core.invokelatest(  # NOJET
                scatter;
                x = edge_xs,
                y = edge_ys,
                line_width = edge_width,
                line_color = prefer_data(
                    prefer_data(
                        configured_edges.colors.final_colors_values,
                        edge_index,
                        configured_edges.colors.colors_configuration.fixed,
                    ),
                    "darkgrey",
                ),
                line_dash = plotly_line_dash(prefer_data(edges.styles, edge_index, graph.configuration.edges_style)),
                name = prefer_data(edges_names, edge_index, nothing),
                mode = "lines",
                # Every edge of a category is in its legend group, so a legend click hides and shows them all.
                legendgroup = legend_group,
                legend = show_in_legend ? configured_edges.legend : nothing,
                showlegend = show_in_legend,
                uid = trace_uid("Edges", edge_index, nothing),
                coloraxis = plotly_axis("color", configured_edges.colors.colors_scale_index),
                # A two points line is hovered only at its ends, where its points hide it, so edges have no hovers.
                hoverinfo = "skip",
            )::GenericTrace{Dict{Symbol, Any}}
            push!(traces, edge_trace)

            if is_empty_value_per_edge !== nothing && is_empty_value_per_edge[edge_index]
                n_empty_value_traces[1] += configured_edges.outline_width > 0 ? 2 : 1
            end
        end
    end

    return nothing
end

# Whether each of the `values` is empty. A function barrier for their type.
function is_empty_per_value(values::AbstractVector{<:AbstractString})::Vector{Bool}
    return Bool[isempty(value) for value in values]
end

# The categories of the points, each with its color. For `AutomaticColors`, these are the (unique) `color_values`, in
# order of appearance, without colors, since Plotly picks them, except the empty one, which is in the `empty_color`.
# Otherwise, these are the keys of the categorical `palette`, with their colors.
function categories_colors(
    palette::AutomaticColors,
    color_values::AbstractVector{<:AbstractString},
)::Vector{Tuple{String, Maybe{String}}}
    return Tuple{String, Maybe{String}}[
        (name, isempty(name) ? palette.empty_color : nothing) for name in unique(color_values)
    ]
end

function categories_colors(palette::CategoricalColors, ::Any)::Vector{Tuple{String, Maybe{String}}}
    return Tuple{String, Maybe{String}}[(name, color) for (name, color) in categorical_colors_dict(palette)]
end

# Push the traces of the points, or of their borders. Plotly gives a trace without a color the next of its default
# colors, counting all the traces before it. The traces of the empty value of `AutomaticColors` (of edges, borders or
# points) take none of these colors. The `n_empty_value_traces` (a single entry) counts them so far, and this adds to
# it. A trace whose default color they would shift gets the color it would have without them, explicitly (see
# `push_points_trace!`). If `color_per_point` is given, it gets the color which Plotly draws for each point, unless the
# point's color is a number on a color scale (see `point_label_colors`). If `trace_per_point` is given, it gets the
# (0-based) index of the trace which draws each shown point.
function push_points_traces!(;
    traces::AbstractVector{GenericTrace},
    scaled_points_xs::ScaledData,
    scaled_points_ys::ScaledData,
    configured_points::ConfiguredScatters,
    points_hovers::Maybe{AbstractVector{<:AbstractString}},
    n_empty_value_traces::AbstractVector{<:Integer},
    color_per_point::Maybe{AbstractVector{Maybe{String}}} = nothing,
    trace_per_point::Maybe{AbstractVector{Int32}} = nothing,
)::Nothing
    if configured_points.colors.final_colors_values !== nothing && (
        configured_points.colors.colors_configuration.palette isa CategoricalColors ||
        configured_points.colors.colors_configuration.palette isa AutomaticColors
    )
        colors_masks = Union{AbstractVector{Bool}, BitVector}[]
        colors_names = String[]
        colors = Maybe{String}[]
        if configured_points.order === nothing
            priorities = nothing
            positions = nothing
        else
            positions = invperm(configured_points.order)  # NOJET
            priorities = Float32[]
        end

        name_color_pairs = Core.invokelatest(
            categories_colors,
            configured_points.colors.colors_configuration.palette,
            configured_points.colors.original_color_values,
        )::Vector{Tuple{String, Maybe{String}}}
        for (name, color) in name_color_pairs
            push!(colors_names, as_string(name))
            push!(colors, color)
            mask = configured_points.colors.original_color_values .== name
            if configured_points.mask !== nothing
                mask .&= configured_points.mask
            end
            push!(colors_masks, mask)
            if configured_points.order !== nothing
                @assert priorities !== nothing
                @assert positions !== nothing
                n_points = sum(mask)
                if n_points > 0
                    push!(priorities, sum(positions[mask]) / n_points)
                else
                    push!(priorities, Inf32)  # UNTESTED
                end
            end
        end

        if priorities === nothing
            color_indices = 1:length(colors_names)
        else
            color_indices = sortperm(priorities)
        end

        is_automatic = configured_points.colors.colors_configuration.palette isa AutomaticColors
        for color_index in color_indices
            mask = colors_masks[color_index]
            if any(mask)
                n_traces = length(traces)
                push_points_trace!(;
                    traces,
                    scaled_points_xs,
                    scaled_points_ys,
                    points_hovers,
                    configured_points,
                    n_empty_value_traces,
                    color_per_point,
                    trace_per_point,
                    mask,
                    name = colors_names[color_index],
                    color = colors[color_index],
                    legend_group_suffix = colors_names[color_index],
                )
                if is_automatic && isempty(colors_names[color_index])
                    n_empty_value_traces[1] += length(traces) - n_traces
                end
            end
        end
    else
        push_points_trace!(;
            traces,
            scaled_points_xs,
            scaled_points_ys,
            points_hovers,
            configured_points,
            n_empty_value_traces,
            color_per_point,
            trace_per_point,
            mask = configured_points.mask,
            name = nothing,
            color = prefer_data(
                configured_points.colors.final_colors_values,
                configured_points.colors.colors_configuration.fixed,
            ),
        )
    end

    return nothing
end

# Push the trace(s) of some of the points (or borders). The `n_empty_value_traces` is the number of the traces before it
# which take no default color (see `push_points_traces!`).
function push_points_trace!(;
    traces::AbstractVector{GenericTrace},
    scaled_points_xs::ScaledData,
    scaled_points_ys::ScaledData,
    points_hovers::Maybe{AbstractVector{<:AbstractString}},
    configured_points::ConfiguredScatters,
    n_empty_value_traces::AbstractVector{<:Integer},
    color_per_point::Maybe{AbstractVector{Maybe{String}}} = nothing,
    trace_per_point::Maybe{AbstractVector{Int32}} = nothing,
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}},
    name::Maybe{AbstractString},
    color::Maybe{Union{AbstractString, AbstractVector{<:Real}, AbstractVector{<:AbstractString}}},
    legend_group_suffix::Maybe{AbstractString} = nothing,
)::Nothing
    order = configured_points.order

    # Assigned once, so the closure below doesn't box it.
    legend_group = if legend_group_suffix === nothing
        configured_points.legend_group
    else
        "$(configured_points.legend_group) $(legend_group_suffix)"
    end

    # The empty category has no legend entry.
    show_in_legend = configured_points.show_in_legend && name !== nothing && !isempty(name)

    # The (1-based) index of the entity of each point of the trace, so a selection can be mapped back to the entities.
    n_points = vector_length(scaled_points_xs.values)

    x_clamping_per_point = scaled_points_xs.clamping_per_value
    y_clamping_per_point = scaled_points_ys.clamping_per_value
    @assert x_clamping_per_point !== nothing && y_clamping_per_point !== nothing
    is_clamped_per_point = (x_clamping_per_point .!= NotClamped) .| (y_clamping_per_point .!= NotClamped)
    if mask !== nothing
        is_clamped_per_point .&= mask
    end

    # Without a color, Plotly gives each trace the next of its default colors. These points get the default color they
    # would have without the traces of the empty value of `AutomaticColors` (see `push_points_traces!`). If these traces
    # shift it, it is given explicitly. The clamped points are a trace of their own, so both traces get the color which
    # the first would have had, explicitly.
    default_color_index = length(traces) - n_empty_value_traces[1]
    trace_color = if color isa AbstractVector
        color
    else
        pinned_trace_color(
            color,
            default_color_index + 1,
            color === nothing &&
                configured_points.colors.colors_configuration.fixed === nothing &&
                (any(is_clamped_per_point) || default_color_index != length(traces)),
        )
    end

    if color_per_point !== nothing
        # Without any color, Plotly gives the (first) trace of these points the default color above.
        default_color = something(
            configured_points.colors.colors_configuration.fixed,
            PLOTLY_DEFAULT_COLORS[mod1(default_color_index + 1, length(PLOTLY_DEFAULT_COLORS))],
        )
        for index in eachindex(color_per_point)
            if prefer_data(mask, index, true)
                if trace_color isa AbstractVector{<:AbstractString}
                    color_per_point[index] = String(trace_color[index])
                elseif !(trace_color isa AbstractVector)
                    color_per_point[index] = String(something(trace_color, default_color))
                end
            end
        end
    end

    # A trace of the points of the `part_mask`. The clamped points are drawn as arrows pointing toward their real place,
    # and are left out of the legend, which shows the symbol of a trace's first point.
    function part_trace(part_mask::Maybe{Union{AbstractVector{Bool}, BitVector}}, is_clamped::Bool)::GenericTrace
        hovers = masked_values(points_hovers, part_mask, order)
        if is_clamped
            angles = masked_values(clamped_arrow_angle.(x_clamping_per_point, y_clamping_per_point), part_mask, order)
        else
            angles = nothing
        end
        return Core.invokelatest(
            scatter;
            x = plotly_values(scaled_points_xs, masked_values(scaled_points_xs.values, part_mask, order)),
            y = plotly_values(scaled_points_ys, masked_values(scaled_points_ys.values, part_mask, order)),
            customdata = masked_values(collect(1:n_points), part_mask, order),
            text = hovers,
            marker_size = prefer_data(
                masked_values(configured_points.pixel_sizes, part_mask, order),
                configured_points.pixel_size,
            ),
            marker_color = prefer_data(
                trace_color isa AbstractVector ? masked_values(trace_color, part_mask, order) : trace_color,
                configured_points.colors.colors_configuration.fixed,
            ),
            marker_symbol = is_clamped ? "arrow-up" : nothing,
            marker_angle = angles,
            marker_line_width = configured_points.outline_width,
            marker_line_color = configured_points.outline_color,
            marker_coloraxis = plotly_axis("color", configured_points.colors.colors_scale_index),
            marker_showscale = is_clamped ? false : configured_points.colors.show_scale,
            legendgroup = show_in_legend ? legend_group : nothing,
            legend = show_in_legend && !is_clamped ? configured_points.legend : nothing,
            showlegend = show_in_legend && !is_clamped,
            name = name,
            uid = trace_uid(configured_points.legend_group, name, is_clamped ? "clamped" : nothing),
            hovertemplate = hovers === nothing ? nothing : "%{text}<extra></extra>",
            hoverinfo = hovers === nothing ? "none" : nothing,
            mode = "markers",
            # Markers at the plot's border extend past it, into the margins which hold them.
            cliponaxis = false,
        )::GenericTrace{Dict{Symbol, Any}}
    end

    # Record the trace just pushed as the trace of the points of the `part_mask`.
    function record_trace!(part_mask::Maybe{Union{AbstractVector{Bool}, BitVector}})::Nothing
        if trace_per_point !== nothing
            trace_index = Int32(length(traces) - 1)
            for index in eachindex(trace_per_point)
                if prefer_data(part_mask, index, true)
                    trace_per_point[index] = trace_index
                end
            end
        end
        return nothing
    end

    if !any(is_clamped_per_point)
        push!(traces, part_trace(mask, false))
        record_trace!(mask)
    else
        unclamped_mask = .!is_clamped_per_point
        if mask !== nothing
            unclamped_mask .&= mask
        end
        if any(unclamped_mask) || !show_in_legend
            push!(traces, part_trace(unclamped_mask, false))
            record_trace!(unclamped_mask)
        else
            # All the points are clamped, so the legend entry is a trace of its own, with no points.
            push!(
                traces,
                Core.invokelatest(
                    scatter;
                    x = [missing],
                    y = [missing],
                    marker_size = configured_points.pixel_size,
                    marker_color = prefer_data(trace_color, configured_points.colors.colors_configuration.fixed),
                    marker_line_width = configured_points.outline_width,
                    marker_line_color = configured_points.outline_color,
                    legendgroup = legend_group,
                    legend = configured_points.legend,
                    showlegend = true,
                    name = name,
                    uid = trace_uid(configured_points.legend_group, name, nothing),
                    hoverinfo = "skip",
                    mode = "markers",
                )::GenericTrace{Dict{Symbol, Any}},
            )
        end
        push!(traces, part_trace(is_clamped_per_point, true))
        record_trace!(is_clamped_per_point)
    end

    return nothing
end

"""
    @kwdef mutable struct LineGraphConfiguration <: AbstractGraphConfiguration
        figure::FigureConfiguration = FigureConfiguration()
        x_axis::AxisConfiguration = AxisConfiguration(; position = MinimumPosition)
        y_axis::AxisConfiguration = AxisConfiguration(; position = MinimumPosition)
        same_scale::Bool = false
        line::LineConfiguration = LineConfiguration()
        show_points::Bool = false
        points_size::Maybe{Float32} = nothing
        points_color::Maybe{String} = nothing
        points_title::Maybe{String} = nothing
        vertical_bands::BandsConfiguration = BandsConfiguration()
        horizontal_bands::BandsConfiguration = BandsConfiguration()
        diagonal_bands::BandsConfiguration = BandsConfiguration()
    end

Configure a graph for showing a single line.

If `show_points` is set, each point is drawn, using the `points_size` and/or `points_color` if specified. The
`points_title` (if any) titles the names of the points in their hovers, as `title: name`. The bands and `same_scale` are
similar to [`PointsGraphConfiguration`](@ref).

Both axes are positioned, as in [`PointsGraphConfiguration`](@ref).
"""
@kwdef mutable struct LineGraphConfiguration <: AbstractGraphConfiguration
    figure::FigureConfiguration = FigureConfiguration()
    x_axis::AxisConfiguration = AxisConfiguration(; position = MinimumPosition)
    y_axis::AxisConfiguration = AxisConfiguration(; position = MinimumPosition)
    same_scale::Bool = false
    line::LineConfiguration = LineConfiguration()
    show_points::Bool = false
    points_size::Maybe{Float32} = nothing
    points_color::Maybe{String} = nothing
    points_title::Maybe{String} = nothing
    vertical_bands::BandsConfiguration = BandsConfiguration()
    horizontal_bands::BandsConfiguration = BandsConfiguration()
    diagonal_bands::BandsConfiguration = BandsConfiguration()
end

function Common.visit_graph_parts(visitor::Function, part::LineGraphConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

"""
    @kwdef mutable struct LineGraphData <: AbstractGraphData
        figure_title::Maybe{String} = nothing
        x::VectorValuesData = VectorValuesData()
        y::VectorValuesData = VectorValuesData()
        points::VectorEntitiesData = VectorEntitiesData()
        vertical_bands::BandsData = BandsData()
        horizontal_bands::BandsData = BandsData()
        diagonal_bands::BandsData = BandsData()
    end

The data for a single line graph.

The `x` and `y` values are required, numeric, and of the same size (the number of points); their titles are the axis
titles. The `points` hold the hovers and mask of the points, which must be of the same size if specified. Masked points
are left out of the line.
"""
@kwdef mutable struct LineGraphData <: AbstractGraphData
    figure_title::Maybe{String} = nothing
    x::VectorValuesData = VectorValuesData()
    y::VectorValuesData = VectorValuesData()
    points::VectorEntitiesData = VectorEntitiesData()
    vertical_bands::BandsData = BandsData()
    horizontal_bands::BandsData = BandsData()
    diagonal_bands::BandsData = BandsData()
end

function Common.visit_graph_parts(visitor::Function, part::LineGraphData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, data::LineGraphData)::Nothing
    validate_numeric_values(context, "x.vector", data.x.vector; is_required = true)
    validate_numeric_values(context, "y.vector", data.y.vector; is_required = true)

    xs = data.x.vector
    @assert xs !== nothing
    validate_vector_is_not_empty(context, "x.vector", xs)
    n_points = Core.invokelatest(vector_length, xs)::Int

    validate_vector_length(context, "y.vector", data.y.vector, "x.vector", n_points)
    validate_hover_lines_length(context, "points", data.points.hover_lines, "x.vector", n_points)
    validate_vector_length(context, "points.mask", data.points.mask, "x.vector", n_points)
    validate_mask_is_not_empty(context, "points.mask", data.points.mask)
    validate_entities_order(context, "points", data.points, "x.vector", n_points; is_ordered = false)

    return nothing
end

"""
A graph showing a single line. See [`LineGraphData`](@ref) and [`LineGraphConfiguration`](@ref).
"""
const LineGraph = Graph{LineGraphData, LineGraphConfiguration}

"""
    function line_graph(;
        [figure_title::Maybe{AbstractString} = nothing,
        x::VectorValuesData = VectorValuesData(),
        y::VectorValuesData = VectorValuesData(),
        points::VectorEntitiesData = VectorEntitiesData(),
        vertical_bands::BandsData = BandsData(),
        horizontal_bands::BandsData = BandsData(),
        diagonal_bands::BandsData = BandsData(),
        configuration::LineGraphConfiguration = LineGraphConfiguration()]
    )::LineGraph

Create a [`LineGraph`](@ref) by initializing only the [`LineGraphData`](@ref) fields (with an optional
[`LineGraphConfiguration`](@ref)).
"""
function line_graph(;
    figure_title::Maybe{AbstractString} = nothing,
    x::VectorValuesData = VectorValuesData(),
    y::VectorValuesData = VectorValuesData(),
    points::VectorEntitiesData = VectorEntitiesData(),
    vertical_bands::BandsData = BandsData(),
    horizontal_bands::BandsData = BandsData(),
    diagonal_bands::BandsData = BandsData(),
    configuration::LineGraphConfiguration = LineGraphConfiguration(),
)::LineGraph
    return LineGraph(
        LineGraphData(; figure_title, x, y, points, vertical_bands, horizontal_bands, diagonal_bands),
        configuration,
    )
end

function Common.graph_to_figure(graph::LineGraph; kind::FigureKind = PlainFigure)::PlotlyFigure
    validate(ValidationContext(["graph"]), graph)

    points_xs = numeric_values(graph.data.x)
    points_ys = numeric_values(graph.data.y)
    @assert points_xs !== nothing
    @assert points_ys !== nothing
    mask = graph.data.points.mask
    scaled_points_xs = scaled_data(graph.configuration.x_axis, points_xs, mask)
    scaled_points_ys = scaled_data(graph.configuration.y_axis, points_ys, mask)

    hovers =
        masked_values(entities_hovers(graph.data.points; names_title = graph.configuration.points_title), mask, nothing)

    traces = Vector{GenericTrace}()

    shown_points_xs = ScaledData(;
        scale_configuration = scaled_points_xs.scale_configuration,
        values = masked_values(scaled_points_xs.values, mask, nothing),
        range = scaled_points_xs.range,
    )
    shown_points_ys = ScaledData(;
        scale_configuration = scaled_points_ys.scale_configuration,
        values = masked_values(scaled_points_ys.values, mask, nothing),
        range = scaled_points_ys.range,
    )

    if graph.configuration.line.is_filled
        fill_mode = fill_to_bottom_mode!(;
            traces,
            y_axis = graph.configuration.y_axis,
            scaled_points_xs = shown_points_xs,
            scaled_ys_range = scaled_points_ys.range,
            line_index = nothing,
        )
    else
        fill_mode = nothing
    end

    push_line_trace!(;
        traces,
        line_index = nothing,
        scaled_points_xs = shown_points_xs,
        scaled_points_ys = shown_points_ys,
        hovers,
        line_color = pinned_trace_color(
            graph.configuration.line.color,
            1,
            graph.configuration.line.is_filled && is_fill_baseline_needed(graph.configuration.y_axis),
        ),
        line_width = graph.configuration.line.width,
        line_style = graph.configuration.line.style,
        mode = graph.configuration.show_points ? "lines+markers" : "lines",
        points_size = graph.configuration.points_size,
        points_color = graph.configuration.points_color,
        fill = fill_mode,
    )

    shapes = Shape[]

    push_vertical_bands_shapes(
        shapes,
        graph.configuration.x_axis,
        scaled_points_xs.range,
        graph.data.vertical_bands,
        graph.configuration.vertical_bands;
        is_plotly_log = true,
    )

    push_horizontal_bands_shapes(
        shapes,
        graph.configuration.y_axis,
        scaled_points_ys.range,
        graph.data.horizontal_bands,
        graph.configuration.horizontal_bands;
        is_plotly_log = true,
    )

    push_diagonal_bands_shapes(
        shapes,
        graph.configuration.x_axis,
        scaled_points_xs.range,
        scaled_points_ys.range,
        graph.data.diagonal_bands,
        graph.configuration.diagonal_bands;
        is_plotly_log = true,
    )

    # Assigned once, so the closure below doesn't box it.
    markers = if graph.configuration.show_points
        line_markers(;
            shown_points_xs = shown_points_xs.values,
            shown_points_ys = shown_points_ys.values,
            points_size = graph.configuration.points_size,
        )
    else
        nothing
    end
    final_layout = finalize_layout(graph) do graph, plot_size
        sides_content = SidesContent(graph; plot_size)
        layout = scatters_layout(;
            graph,
            scaled_xs_range = scaled_points_xs.range,
            scaled_ys_range = scaled_points_ys.range,
            shapes,
            has_legend = false,
            has_hovers = hovers !== nothing,
            sides_content,
            markers,
            is_scripted = kind === ScriptedFigure,
        )
        set_layout_margins!(layout, graph.configuration.figure, sides_content)
        fit_same_scale_domains!(layout, graph.configuration; plot_size, kind)
        return layout
    end
    set_layout_ui_revision!(final_layout, graph, kind)

    return plotly_figure(traces, final_layout)
end

"""
    @kwdef mutable struct LinesGraphConfiguration <: AbstractGraphConfiguration
        figure::FigureConfiguration = FigureConfiguration()
        x_axis::AxisConfiguration = AxisConfiguration(; position = MinimumPosition)
        y_axis::AxisConfiguration = AxisConfiguration(; position = MinimumPosition)
        same_scale::Bool = false
        line::LineConfiguration = LineConfiguration()
        show_points::Bool = false
        points_size::Maybe{Float32} = nothing
        points_color::Maybe{String} = nothing
        points_title::Maybe{String} = nothing
        vertical_bands::BandsConfiguration = BandsConfiguration()
        horizontal_bands::BandsConfiguration = BandsConfiguration()
        diagonal_bands::BandsConfiguration = BandsConfiguration()
        legend::LegendConfiguration = LegendConfiguration()
        stacking::Maybe{Stacking} = nothing
    end

Configure a graph for showing multiple lines.

This is similar to [`LineGraphConfiguration`](@ref), with the addition of the `legend`. If it is shown, then the data
must specify the `name` of each shown line.

If `stacking` is specified, we stack the values on top of each other. Stacking can't be combined with a log `y_axis`.
Stacking inserts points into the lines, so the points of the lines can't have names or hovers. With `StackFractions`,
the (scaled) values must not be negative.

Both axes are positioned, as in [`PointsGraphConfiguration`](@ref).
"""
@kwdef mutable struct LinesGraphConfiguration <: AbstractGraphConfiguration
    figure::FigureConfiguration = FigureConfiguration()
    x_axis::AxisConfiguration = AxisConfiguration(; position = MinimumPosition)
    y_axis::AxisConfiguration = AxisConfiguration(; position = MinimumPosition)
    same_scale::Bool = false
    line::LineConfiguration = LineConfiguration()
    show_points::Bool = false
    points_size::Maybe{Float32} = nothing
    points_color::Maybe{String} = nothing
    points_title::Maybe{String} = nothing
    vertical_bands::BandsConfiguration = BandsConfiguration()
    horizontal_bands::BandsConfiguration = BandsConfiguration()
    diagonal_bands::BandsConfiguration = BandsConfiguration()
    legend::LegendConfiguration = LegendConfiguration()
    stacking::Maybe{Stacking} = nothing
end

function Common.visit_graph_parts(visitor::Function, part::LinesGraphConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(  # NOFLOSS
    context::ValidationContext,
    configuration::Union{LineGraphConfiguration, LinesGraphConfiguration},
)::Nothing
    validate_field(context, "figure", configuration.figure)
    validate_field(context, "x_axis", configuration.x_axis)
    validate_axis_fields(context, configuration, "x_axis")
    validate_field(context, "y_axis", configuration.y_axis)
    validate_axis_fields(context, configuration, "y_axis")
    validate_field(context, "line", configuration.line)
    if configuration isa LinesGraphConfiguration
        validate_field(context, "legend", configuration.legend)
    end

    validate_in(context, "points_size") do
        return validate_is_above(context, configuration.points_size, 0)
    end
    validate_in(context, "points_color") do
        return validate_is_color(context, configuration.points_color)
    end

    validate_field(context, "vertical_bands", configuration.vertical_bands, configuration.x_axis)
    validate_field(context, "horizontal_bands", configuration.horizontal_bands, configuration.y_axis)
    validate_field(context, "diagonal_bands", configuration.diagonal_bands, configuration.x_axis)

    if !configuration.show_points
        if configuration.points_size !== nothing
            throw(ArgumentError("can't specify $(location(context)).points_size w/o $(location(context)).show_points"))
        end

        if configuration.points_color !== nothing
            throw(ArgumentError("can't specify $(location(context)).points_color w/o $(location(context)).show_points"))
        end
    end

    if configuration.diagonal_bands.low.offset !== nothing ||
       configuration.diagonal_bands.middle.offset !== nothing ||
       configuration.diagonal_bands.high.offset !== nothing
        validate_matching_scales("diagonal bands require", configuration.x_axis, configuration.y_axis)
    end

    if configuration.same_scale
        validate_matching_scales("same_scale requires", configuration.x_axis, configuration.y_axis)
    end

    if configuration isa LinesGraphConfiguration &&
       configuration.y_axis.scale.log_base !== nothing &&
       configuration.stacking !== nothing
        throw(
            ArgumentError(
                "can't specify both $(location(context)).stacking and $(location(context)).y_axis.scale.log_base",
            ),
        )
    end

    return nothing
end

"""
    @kwdef mutable struct LineData <: AbstractPartData
        x::VectorValuesData = VectorValuesData()
        y::VectorValuesData = VectorValuesData()
        points::VectorEntitiesData = VectorEntitiesData()
        name::Maybe{String} = nothing
        hover::Maybe{String} = nothing
        is_shown::Bool = true
        color::Maybe{String} = nothing
        width::Maybe{Float32} = nothing
        style::Maybe{LineStyle} = nothing
        points_size::Maybe{Float32} = nothing
        points_color::Maybe{String} = nothing
    end

One line of a [`LinesGraphData`](@ref). The `x` and `y` values are required, numeric, and of the same size (the number
of points of this line). The `points` hold the hovers and mask of these points; masked points are left out of the line.
The `name` is shown in the legend. The `hover` (if any) is prefixed to the hover of each point. A line which is not
`is_shown` is left out of the graph. The `color`, `width`, `style`, `points_size` and `points_color` override the
[`LinesGraphConfiguration`](@ref) for this line; a `nothing` means the configuration default is used.
"""
@kwdef mutable struct LineData <: AbstractPartData
    x::VectorValuesData = VectorValuesData()
    y::VectorValuesData = VectorValuesData()
    points::VectorEntitiesData = VectorEntitiesData()
    name::Maybe{String} = nothing
    hover::Maybe{String} = nothing
    is_shown::Bool = true
    color::Maybe{String} = nothing
    width::Maybe{Float32} = nothing
    style::Maybe{LineStyle} = nothing
    points_size::Maybe{Float32} = nothing
    points_color::Maybe{String} = nothing
end

function Common.visit_graph_parts(visitor::Function, part::LineData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, line::LineData)::Nothing
    validate_numeric_values(context, "x.vector", line.x.vector; is_required = true)
    validate_numeric_values(context, "y.vector", line.y.vector; is_required = true)

    xs = line.x.vector
    @assert xs !== nothing
    validate_vector_is_not_empty(context, "x.vector", xs)
    n_points = vector_length(xs)

    validate_vector_length(context, "y.vector", line.y.vector, "x.vector", n_points)
    validate_hover_lines_length(context, "points", line.points.hover_lines, "x.vector", n_points)
    validate_vector_length(context, "points.mask", line.points.mask, "x.vector", n_points)
    if line.is_shown
        validate_mask_is_not_empty(context, "points.mask", line.points.mask)
    end
    validate_entities_order(context, "points", line.points, "x.vector", n_points; is_ordered = false)

    # These color names are used directly as Plotly colors; validate them (an invalid color name would otherwise be
    # silently rendered black by Plotly).
    validate_in(context, "color") do
        validate_is_color(context, line.color)
        return nothing
    end
    validate_in(context, "points_color") do
        validate_is_color(context, line.points_color)
        return nothing
    end

    return nothing
end

"""
    @kwdef mutable struct LinesGraphData <: AbstractGraphData
        figure_title::Maybe{String} = nothing
        lines::Vector{LineData} = LineData[]
        order::Maybe{Vector{Int32}} = nothing
        vertical_bands::BandsData = BandsData()
        horizontal_bands::BandsData = BandsData()
        diagonal_bands::BandsData = BandsData()
    end

The data for a multi-line graph, a [`LineData`](@ref) per line.

The axes titles are the titles of the `x` (and `y`) values of the lines: all the lines that give one must give the
same. The `name` of every shown line is required if the `legend` of the [`LinesGraphConfiguration`](@ref) is shown.

If `order` is specified, we draw the lines in that order, so later lines appear on top of (or, when stacking, above)
earlier ones.
"""
@kwdef mutable struct LinesGraphData <: AbstractGraphData
    figure_title::Maybe{String} = nothing
    lines::Vector{LineData} = LineData[]
    order::Maybe{Vector{Int32}} = nothing
    vertical_bands::BandsData = BandsData()
    horizontal_bands::BandsData = BandsData()
    diagonal_bands::BandsData = BandsData()
end

function Common.visit_graph_parts(visitor::Function, part::LinesGraphData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, data::LinesGraphData)::Nothing
    validate_vector_is_not_empty(context, "lines", data.lines)
    validate_vector_length(context, "order", data.order, "lines", length(data.lines))

    validate_vector_entries(context, "lines", data.lines) do _, line
        validate(context, line)
        return nothing
    end
    validate_some_are_shown(context, "lines", data.lines)

    shared_values_title(context, "lines", "x", VectorValuesData[line.x for line in data.lines])
    shared_values_title(context, "lines", "y", VectorValuesData[line.y for line in data.lines])

    return nothing
end

"""
A graph showing multiple lines. See [`LinesGraphData`](@ref) and [`LinesGraphConfiguration`](@ref).
"""
const LinesGraph = Graph{LinesGraphData, LinesGraphConfiguration}

"""
    function lines_graph(;
        [figure_title::Maybe{AbstractString} = nothing,
        lines::AbstractVector{LineData} = LineData[],
        order::Maybe{AbstractVector{<:Integer}} = nothing,
        vertical_bands::BandsData = BandsData(),
        horizontal_bands::BandsData = BandsData(),
        diagonal_bands::BandsData = BandsData(),
        configuration::LinesGraphConfiguration = LinesGraphConfiguration()]
    )::LinesGraph

Create a [`LinesGraph`](@ref) by initializing only the [`LinesGraphData`](@ref) fields (with an optional
[`LinesGraphConfiguration`](@ref)).
"""
function lines_graph(;
    figure_title::Maybe{AbstractString} = nothing,
    lines::AbstractVector{LineData} = LineData[],
    order::Maybe{AbstractVector{<:Integer}} = nothing,
    vertical_bands::BandsData = BandsData(),
    horizontal_bands::BandsData = BandsData(),
    diagonal_bands::BandsData = BandsData(),
    configuration::LinesGraphConfiguration = LinesGraphConfiguration(),
)::LinesGraph
    return LinesGraph(
        LinesGraphData(; figure_title, lines, order, vertical_bands, horizontal_bands, diagonal_bands),
        configuration,
    )
end

function Common.validate_graph(graph::Union{LineGraph, LinesGraph})::Nothing  # NOFLOSS
    if graph isa LineGraph
        validate_values(
            ValidationContext(["graph.data.x.vector"]),
            numeric_values(graph.data.x),
            ValidationContext(["graph.configuration.x_axis"]),
            graph.configuration.x_axis,
        )

        validate_values(
            ValidationContext(["graph.data.y.vector"]),
            numeric_values(graph.data.y),
            ValidationContext(["graph.configuration.y_axis"]),
            graph.configuration.y_axis,
        )

    elseif graph isa LinesGraph
        for (line_index, line) in enumerate(graph.data.lines)
            validate_values(
                ValidationContext(["graph.data.lines", line_index, "x.vector"]),
                numeric_values(line.x),
                ValidationContext(["graph.configuration.x_axis"]),
                graph.configuration.x_axis,
            )

            ys = numeric_values(line.y)
            ys_context = ValidationContext(["graph.data.lines", line_index, "y.vector"])
            validate_values(
                ys_context,
                ys,
                ValidationContext(["graph.configuration.y_axis"]),
                graph.configuration.y_axis,
            )

            if graph.configuration.stacking == StackFractions
                @assert ys !== nothing
                for (y_index, y_value) in enumerate(ys)
                    scaled_value = scale_axis_value(graph.configuration.y_axis.scale, y_value)
                    if scaled_value !== nothing && scaled_value < 0
                        throw(
                            ArgumentError(
                                "too low scaled $(location(ys_context))[$(y_index)]: $(scaled_value)\n" *
                                "is not at least: 0\n" *
                                "when using graph.configuration.stacking: StackFractions",
                            ),
                        )
                    end
                end
            end

            # Stacking inserts points into the lines, which have no hover of their own.
            if graph.configuration.stacking !== nothing && entities_hovers(line.points) !== nothing
                throw(
                    ArgumentError(
                        "can't specify both graph.data.lines[$(line_index)].points.(names,hover_lines)\n" *
                        "and graph.configuration.stacking",
                    ),
                )
            end
        end

    else
        @assert false
    end

    if graph.configuration.diagonal_bands.low.offset !== nothing ||
       graph.configuration.diagonal_bands.middle.offset !== nothing ||
       graph.configuration.diagonal_bands.high.offset !== nothing ||
       graph.data.diagonal_bands.low_offset !== nothing ||
       graph.data.diagonal_bands.middle_offset !== nothing ||
       graph.data.diagonal_bands.high_offset !== nothing
        validate_matching_scales("diagonal bands require", graph.configuration.x_axis, graph.configuration.y_axis)
    end

    validate_graph_bands(
        "vertical_bands",
        graph.configuration.vertical_bands,
        graph.data.vertical_bands,
        graph.configuration.x_axis,
    )
    validate_graph_bands(
        "horizontal_bands",
        graph.configuration.horizontal_bands,
        graph.data.horizontal_bands,
        graph.configuration.y_axis,
    )
    validate_graph_bands(
        "diagonal_bands",
        graph.configuration.diagonal_bands,
        graph.data.diagonal_bands,
        graph.configuration.x_axis,
    )

    if graph isa LinesGraph && graph.configuration.legend.show
        for (line_index, line) in enumerate(graph.data.lines)
            if line.is_shown && line.name === nothing
                throw(
                    ArgumentError(
                        "must specify graph.data.lines[$(line_index)].name for graph.configuration.legend.show",
                    ),
                )
            end
        end
    end

    return nothing
end

function Common.graph_to_figure(graph::LinesGraph; kind::FigureKind = PlainFigure)::PlotlyFigure
    validate(ValidationContext(["graph"]), graph)

    lines = graph.data.lines
    lines_indices = shown_indices(prefer_data(graph.data.order, 1:length(lines)), lines)

    # The hidden points are collected into the ranges here; the shown ones below, after the stacking (if any) unified
    # them. Stacked, the Y range is that of the totals, which the hidden points are not part of.
    implicit_scaled_xs_range = MaybeRange()
    implicit_scaled_ys_range = MaybeRange()

    scaled_lines_points_xs = AbstractVector{<:Real}[]
    scaled_lines_points_ys = AbstractVector{<:Real}[]
    lines_points_hovers = Maybe{AbstractVector{<:AbstractString}}[]
    for line_index in lines_indices
        line = lines[line_index]
        points_xs = numeric_values(line.x)
        points_ys = numeric_values(line.y)
        @assert points_xs !== nothing
        @assert points_ys !== nothing
        mask = line.points.mask
        scaled_points_xs = scale_axis_values(graph.configuration.x_axis.scale, points_xs)
        scaled_points_ys = scale_axis_values(graph.configuration.y_axis.scale, points_ys)
        collect_hidden_range!(implicit_scaled_xs_range, graph.configuration.x_axis.scale, scaled_points_xs, mask)
        if graph.configuration.stacking === nothing
            collect_hidden_range!(implicit_scaled_ys_range, graph.configuration.y_axis.scale, scaled_points_ys, mask)
        end
        push!(scaled_lines_points_xs, masked_values(scaled_points_xs, mask, nothing))
        push!(scaled_lines_points_ys, masked_values(scaled_points_ys, mask, nothing))
        push!(
            lines_points_hovers,
            masked_values(entities_hovers(line.points; names_title = graph.configuration.points_title), mask, nothing),
        )
    end

    stacked_scaled_ys_range = MaybeRange()
    if graph.configuration.stacking !== nothing
        scaled_lines_points_xs, scaled_lines_points_ys, stacked_scaled_ys_range =
            unify_lines_points(scaled_lines_points_xs, scaled_lines_points_ys)
    end

    for scaled_points_xs in scaled_lines_points_xs
        collect_range!(implicit_scaled_xs_range, scaled_points_xs)
    end
    scaled_xs_range = final_scaled_range(implicit_scaled_xs_range, graph.configuration.x_axis)

    if graph.configuration.stacking == StackValues
        implicit_scaled_ys_range = stacked_scaled_ys_range
    else
        for scaled_points_ys in scaled_lines_points_ys
            collect_range!(implicit_scaled_ys_range, scaled_points_ys)
        end
    end
    scaled_ys_range = final_scaled_range(implicit_scaled_ys_range, graph.configuration.y_axis)

    traces = Vector{GenericTrace}()

    if graph.configuration.stacking === nothing
        stack_group = nothing
        group_norm = nothing

    else
        stack_group = "stacked"

        if graph.configuration.stacking == StackValues
            group_norm = nothing
        elseif graph.configuration.stacking == StackFractions
            if graph.configuration.y_axis.scale.percent
                scaled_ys_range = Range(; minimum = 0, maximum = 100)
                group_norm = "percent"
            else
                scaled_ys_range = Range(; minimum = 0, maximum = 1)
                group_norm = "fraction"
            end
        else
            @assert false
        end
    end

    has_hovers = false
    is_stacked = graph.configuration.stacking !== nothing
    # Assigned once, so the closure below doesn't box it.
    markers = if graph.configuration.show_points
        ScatterMarkers(; xs = Float32[], ys = is_stacked ? nothing : Float32[], radii = Float32[])
    else
        nothing
    end
    for (position, line_index) in enumerate(lines_indices)
        line = lines[line_index]

        line_points_xs = ScaledData(;
            scale_configuration = graph.configuration.x_axis.scale,
            values = scaled_lines_points_xs[position],
            range = scaled_xs_range,
        )
        line_points_ys = ScaledData(;
            scale_configuration = graph.configuration.y_axis.scale,
            values = scaled_lines_points_ys[position],
            range = scaled_ys_range,
        )

        if markers !== nothing
            line_marks = line_markers(;
                shown_points_xs = line_points_xs.values,
                shown_points_ys = line_points_ys.values,
                points_size = prefer_data(line.points_size, graph.configuration.points_size),
                is_stacked,
            )
            append!(markers.xs, line_marks.xs)
            markers_ys = markers.ys
            if markers_ys !== nothing
                line_ys = line_marks.ys
                @assert line_ys !== nothing
                append!(markers_ys, line_ys)
            end
            append!(markers.radii, line_marks.radii)
        end

        if !graph.configuration.line.is_filled
            fill_mode = "none"
        elseif graph.configuration.stacking === nothing
            fill_mode = fill_to_bottom_mode!(;
                traces,
                y_axis = graph.configuration.y_axis,
                scaled_points_xs = line_points_xs,
                scaled_ys_range,
                line_index,
            )
        else
            fill_mode = position == 1 ? "tozeroy" : "tonexty"
        end

        line_hover = line.hover
        hovers = joined_hovers(
            line_hover === nothing ? nothing : fill(line_hover, length(scaled_lines_points_xs[position])),
            lines_points_hovers[position],
        )
        has_hovers |= hovers !== nothing

        push_line_trace!(;
            traces,
            line_index,
            scaled_points_xs = line_points_xs,
            scaled_points_ys = line_points_ys,
            hovers,
            name = line.name,
            line_color = pinned_trace_color(
                prefer_data(line.color, graph.configuration.line.color),
                position,
                graph.configuration.line.is_filled &&
                    graph.configuration.stacking === nothing &&
                    is_fill_baseline_needed(graph.configuration.y_axis),
            ),
            line_width = prefer_data(line.width, graph.configuration.line.width),
            line_style = prefer_data(line.style, graph.configuration.line.style),
            mode = graph.configuration.show_points ? "lines+markers" : "lines",
            points_size = prefer_data(line.points_size, graph.configuration.points_size),
            points_color = prefer_data(line.points_color, graph.configuration.points_color),
            show_in_legend = graph.configuration.legend.show,
            fill = fill_mode,
            stack_group,
            group_norm,
        )
    end

    shapes = Shape[]

    push_vertical_bands_shapes(
        shapes,
        graph.configuration.x_axis,
        scaled_xs_range,
        graph.data.vertical_bands,
        graph.configuration.vertical_bands;
        is_plotly_log = true,
    )

    push_horizontal_bands_shapes(
        shapes,
        graph.configuration.y_axis,
        scaled_ys_range,
        graph.data.horizontal_bands,
        graph.configuration.horizontal_bands;
        is_plotly_log = true,
    )

    push_diagonal_bands_shapes(
        shapes,
        graph.configuration.x_axis,
        scaled_xs_range,
        scaled_ys_range,
        graph.data.diagonal_bands,
        graph.configuration.diagonal_bands;
        is_plotly_log = true,
    )

    # Each pass of the layout records its own pixel patches; the last pass is the final one.
    final_pixel_patches = Ref{Maybe{PixelPatches}}(nothing)

    # Rebound, so the closure doesn't box them.
    final_layout = let has_hovers = has_hovers, scaled_ys_range = scaled_ys_range
        finalize_layout(graph) do graph, plot_size
            final_pixel_patches[] = kind === ScriptedFigure ? PixelPatches() : nothing
            sides_content = SidesContent(graph; plot_size)
            layout = scatters_layout(;
                graph,
                scaled_xs_range,
                scaled_ys_range,
                shapes,
                has_legend = graph.configuration.legend.show,
                has_hovers,
                sides_content,
                markers,
                is_scripted = kind === ScriptedFigure,
            )

            if graph.configuration.legend.show
                set_layout_legend!(layout, 1; title = nothing, is_data_legend = true)
                items = legend_side_panel_items(;
                    legend = plotly_legend(1),
                    labels = String[
                        line.name::String for line in graph.data.lines if line.is_shown && line.name !== nothing
                    ],
                    title = nothing,
                    legend_configuration = graph.configuration.legend,
                    default_order = CATEGORICAL_LEGEND_ORDER,
                    sides_content,
                )
                place_side_panel!(
                    layout,
                    graph.configuration.figure,
                    items;
                    sides_content,
                    pixel_patches = final_pixel_patches[],
                )
            end
            set_layout_margins!(layout, graph.configuration.figure, sides_content)
            fit_same_scale_domains!(layout, graph.configuration; plot_size, kind)
            return layout
        end
    end
    set_layout_pixel_patches!(final_layout, final_pixel_patches[])
    set_layout_ui_revision!(final_layout, graph, kind)

    return plotly_figure(traces, final_layout)
end

function unify_lines_points(
    lines_points_xs::AbstractVector{<:AbstractVector{<:Real}},
    lines_points_ys::AbstractVector{<:AbstractVector{<:Real}},
)::Tuple{Vector{Vector{Float32}}, Vector{Vector{Float32}}, MaybeRange}
    n_lines = length(lines_points_xs)

    # The lines are stacked on top of each other, so this covers their accumulated values, not the values of any one of
    # them. The stack is built up from zero, so zero is always in the range.
    stacked_range = MaybeRange(; minimum = 0, maximum = 0)

    unified_xs = Vector{Vector{Float32}}()
    unified_ys = Vector{Vector{Float32}}()

    zero_before = zeros(Bool, n_lines)
    zero_after = zeros(Bool, n_lines)

    for _ in 1:n_lines
        push!(unified_xs, Vector{Float32}())
        push!(unified_ys, Vector{Float32}())
    end

    last_x = nothing
    last_y = nothing

    next_point_indices = fill(1, n_lines)

    while true
        unified_x = nothing

        for line_index in 1:n_lines
            point_index = next_point_indices[line_index]
            if point_index <= length(lines_points_xs[line_index])
                if unified_x === nothing
                    unified_x = lines_points_xs[line_index][point_index]
                else
                    unified_x = min(unified_x, lines_points_xs[line_index][point_index])
                end
            end
        end

        if unified_x === nothing
            return (unified_xs, unified_ys, stacked_range)
        end

        if unified_x != last_x
            last_x = unified_x
            last_y = 0
        end

        for line_index in 1:n_lines
            point_index = next_point_indices[line_index]
            next_x = lines_points_xs[line_index][min(point_index, length(lines_points_xs[line_index]))]

            if unified_x > next_x
                if !zero_after[line_index]
                    push!(unified_xs[line_index], next_x)
                    push!(unified_xs[line_index], next_x)
                    push!(unified_ys[line_index], 0)
                    zero_after[line_index] = true
                end
                push!(unified_xs[line_index], unified_x)
                push!(unified_ys[line_index], 0)

            else
                next_y = lines_points_ys[line_index][point_index]

                if unified_x == next_x
                    if zero_before[line_index]
                        push!(unified_xs[line_index], unified_x)
                        push!(unified_ys[line_index], 0)
                        push!(unified_xs[line_index], unified_x)
                        zero_before[line_index] = false
                    end
                    last_y += next_y
                    push!(unified_xs[line_index], next_x)
                    push!(unified_ys[line_index], next_y)
                    next_point_indices[line_index] += 1

                elseif point_index == 1
                    push!(unified_xs[line_index], unified_x)
                    push!(unified_ys[line_index], 0)
                    push!(unified_xs[line_index], unified_x)
                    zero_before[line_index] = true

                else
                    @assert !zero_before[line_index]
                    prev_x = lines_points_xs[line_index][point_index - 1]
                    prev_y = lines_points_ys[line_index][point_index - 1]
                    push!(unified_xs[line_index], unified_x)
                    mid_y = prev_y + (next_y - prev_y) * (unified_x - prev_x) / (next_x - prev_x)
                    push!(unified_ys[line_index], mid_y)
                    last_y += mid_y
                end
            end
        end

        collect_range!(stacked_range, (last_y,))
    end
end

# Plotly's default colors, which it gives in turn to each trace that doesn't specify one. A fill baseline (see
# `fill_to_bottom_mode!`) takes one of these too, so we pin the color of each line to the default it would have had.
const PLOTLY_DEFAULT_COLORS =
    ["#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd", "#8c564b", "#e377c2", "#7f7f7f", "#bcbd22", "#17becf"]

# Whether filling a line down to the bottom of the Y axis needs a baseline trace (see `fill_to_bottom_mode!`).
function is_fill_baseline_needed(y_axis::AxisConfiguration)::Bool
    return y_axis.scale.log_base === Log2Base
end

# The color of the trace at `position` (counting from 1). If `is_pinned` and it has none, this is the Plotly default it
# would have had.
function pinned_trace_color(color::Maybe{AbstractString}, position::Integer, is_pinned::Bool)::Maybe{AbstractString}
    if color === nothing && is_pinned
        return PLOTLY_DEFAULT_COLORS[mod1(position, length(PLOTLY_DEFAULT_COLORS))]
    else
        return color
    end
end

# The Plotly fill mode for filling a line down to the bottom of the Y axis. Plotly's `tozeroy` fills down to zero, which
# is the bottom of a Plotly log axis, but is the scaled value of 1 on a `Log2Base` axis. There we push an invisible
# baseline trace far below the bottom of the axis, and fill down to it instead, so the fill reaches the plot's bottom
# even if the axis is widened. The baseline's `uid` is of its line, by its `line_index` (if any).
function fill_to_bottom_mode!(;
    traces::AbstractVector{GenericTrace},
    y_axis::AxisConfiguration,
    scaled_points_xs::ScaledData,
    scaled_ys_range::Range,
    line_index::Maybe{Integer},
)::AbstractString
    if is_fill_baseline_needed(y_axis)
        far_scaled_ys_range =
            far_range(scaled_ys_range, y_axis.scale; is_plotly_log = true, spans = FAR_TRACE_RANGE_SPANS)
        push!(
            traces,
            Core.invokelatest(
                scatter;
                x = plotly_values(scaled_points_xs, scaled_points_xs.values),
                y = fill(far_scaled_ys_range.minimum, length(scaled_points_xs.values)),
                mode = "lines",
                line_width = 0,
                hoverinfo = "skip",
                showlegend = false,
                uid = trace_uid("Line", line_index, "baseline"),
            )::GenericTrace{Dict{Symbol, Any}},
        )
        return "tonexty"
    else
        return "tozeroy"
    end
end

# Push the trace of a line. Its `uid` is of the line, by its `line_index` (if any).
function push_line_trace!(;
    traces::AbstractVector{GenericTrace},
    line_index::Maybe{Integer},
    scaled_points_xs::ScaledData,
    scaled_points_ys::ScaledData,
    hovers::Maybe{AbstractVector{<:AbstractString}} = nothing,
    line_color::Maybe{AbstractString},
    line_width::Maybe{Real},
    line_style::Maybe{LineStyle},
    name::Maybe{AbstractString} = nothing,
    legend_group::Maybe{AbstractString} = nothing,
    show_in_legend::Bool = false,
    mode::AbstractString,
    points_size::Maybe{Real},
    points_color::Maybe{AbstractString},
    fill::Maybe{AbstractString},
    stack_group::Maybe{AbstractString} = nothing,
    group_norm::Maybe{AbstractString} = nothing,
)::Nothing
    push!(  # NOJET
        traces,
        Core.invokelatest(
            scatter;
            x = plotly_values(scaled_points_xs, scaled_points_xs.values),
            y = plotly_values(scaled_points_ys, scaled_points_ys.values),
            text = hovers,
            hovertemplate = hovers === nothing ? nothing : "%{text}<extra></extra>",
            hoverinfo = hovers === nothing ? "none" : nothing,
            marker_size = points_size,
            marker_color = points_color,
            legendgroup = show_in_legend ? legend_group : nothing,
            showlegend = show_in_legend,
            name = name,
            uid = trace_uid("Line", line_index, nothing),
            mode,
            line_color,
            line_width,
            line_dash = plotly_line_dash(line_style),
            fill,
            stackgroup = stack_group,
            groupnorm = group_norm,
            # Markers at the plot's border extend past it, into the margins which hold them.
            cliponaxis = false,
        )::GenericTrace{Dict{Symbol, Any}},
    )

    return nothing
end

# The titles of the X and Y axes given in the graph data.
function data_axes_titles(  # NOFLOSS
    graph::Union{PointsGraph, LineGraph},
)::Tuple{Maybe{AbstractString}, Maybe{AbstractString}}
    return (graph.data.x.title, graph.data.y.title)
end

function data_axes_titles(graph::LinesGraph)::Tuple{Maybe{AbstractString}, Maybe{AbstractString}}
    context = ValidationContext(["graph.data"])
    lines = graph.data.lines
    return (
        shared_values_title(context, "lines", "x", VectorValuesData[line.x for line in lines]),
        shared_values_title(context, "lines", "y", VectorValuesData[line.y for line in lines]),
    )
end

function scatters_layout(;  # NOFLOSS
    graph::Union{PointsGraph, LineGraph, LinesGraph},
    scaled_xs_range::Range,
    scaled_ys_range::Range,
    shapes::AbstractVector{Shape},
    has_legend::Bool,
    has_hovers::Bool = false,
    sides_content::SidesContent,
    markers::Maybe{ScatterMarkers} = nothing,
    is_scripted::Bool = false,
)::Layout
    layout = plotly_layout(
        graph.configuration.figure;
        sides_content,
        title = graph.data.figure_title,
        has_legend,
        has_hovers,
        shapes,
    )

    x_axis_title, y_axis_title = data_axes_titles(graph)
    x_axis = graph.configuration.x_axis
    y_axis = graph.configuration.y_axis

    shown_xs_range, shown_ys_range = shown_ranges(graph.configuration, scaled_xs_range, scaled_ys_range)

    if markers !== nothing
        add_markers!(
            sides_content;
            x_fractions = range_fractions(markers.xs, shown_xs_range),
            y_fractions = markers.ys === nothing ? nothing : range_fractions(markers.ys, shown_ys_range),
            radii = markers.radii,
        )
    end

    x_line_place = axis_line_place(
        x_axis;
        field = "x_axis",
        other_axis_configuration = y_axis,
        other_range = shown_ys_range,
        other_least_pixel_length = sides_content.least_plot_size.height,
    )
    y_line_place = axis_line_place(
        y_axis;
        field = "y_axis",
        other_axis_configuration = x_axis,
        other_range = shown_xs_range,
        other_least_pixel_length = sides_content.least_plot_size.width,
    )

    set_layout_axis!(
        layout,
        "xaxis",
        graph.configuration.x_axis;
        sides_content,
        title = prefer_data(x_axis_title, graph.configuration.x_axis.title),
        range = shown_xs_range,
        is_plotly_log = true,
        line_place = x_line_place,
    )

    set_layout_axis!(
        layout,
        "yaxis",
        graph.configuration.y_axis;
        sides_content,
        title = prefer_data(y_axis_title, graph.configuration.y_axis.title),
        range = shown_ys_range,
        is_plotly_log = true,
        line_place = y_line_place,
    )

    if graph.configuration.same_scale
        set_layout_same_scale!(layout, graph.configuration, shown_xs_range, shown_ys_range)
    end

    # Plotly keeps an axis line at its place on the paper, while a zoom or a pan (or Plotly keeping the same scale)
    # moves the ranges, so the script keeps each axis line at its value.
    if is_scripted && (x_line_place !== nothing || y_line_place !== nothing)
        axis_lines = Dict{String, Float32}()
        for (axis, line_place) in (("xaxis", x_line_place), ("yaxis", y_line_place))
            if line_place !== nothing
                axis_lines[axis] = line_place.value
            end
        end
        layout_meta(layout)[SOME_GRAPHS_AXIS_LINES_KEY] = axis_lines
    end

    return layout
end

# The fraction of the `range` (from 0 to 1) at which each of the (scaled) `values` is.
function range_fractions(values::AbstractVector{<:Real}, range::Range)::Vector{Float32}
    span = range.maximum - range.minimum
    return Float32[span > 0 ? (value - range.minimum) / span : 0.5 for value in values]
end

# The (scaled) ranges which the x and y axes of a scatter graph show. The line of an axis at a `ZeroPosition` is at the
# other axis' 0, so that axis shows it if it can.
function shown_ranges(  # NOFLOSS
    configuration::Union{PointsGraphConfiguration, LineGraphConfiguration, LinesGraphConfiguration},
    scaled_xs_range::Range,
    scaled_ys_range::Range,
)::Tuple{Range, Range}
    x_axis = configuration.x_axis
    y_axis = configuration.y_axis
    shown_xs_range =
        y_axis.position == ZeroPosition ? zero_forced_range(scaled_xs_range, x_axis.scale) : scaled_xs_range
    shown_ys_range =
        x_axis.position == ZeroPosition ? zero_forced_range(scaled_ys_range, y_axis.scale) : scaled_ys_range
    return (shown_xs_range, shown_ys_range)
end

# The (scaled) ranges which Plotly shows on the axes of a scatter graph with the `same_scale`, in a plot area of
# `plot_width` by `plot_height` pixels. Plotly lengthens the `shown_xs_range` or the `shown_ys_range`, so both axes
# have the same pixels per unit (see `set_layout_same_scale!`). A free axis grows around its middle, or away from its
# only given bound. An axis with an explicit range keeps it, but Plotly shrinks the plot area along it toward its high
# end. Within the whole plot area, this is the same as a range which grows below its minimum.
function same_scale_shown_ranges(  # NOFLOSS
    configuration::Union{PointsGraphConfiguration, LineGraphConfiguration, LinesGraphConfiguration},
    shown_xs_range::Range,
    shown_ys_range::Range;
    plot_width::Real,
    plot_height::Real,
)::Tuple{Range, Range}
    xs_span = shown_xs_range.maximum - shown_xs_range.minimum
    ys_span = shown_ys_range.maximum - shown_ys_range.minimum
    if xs_span <= 0 || ys_span <= 0
        return (shown_xs_range, shown_ys_range)
    end
    pixels_per_unit = min(plot_width / xs_span, plot_height / ys_span)
    return (
        same_scale_shown_range(configuration.x_axis, shown_xs_range, plot_width / pixels_per_unit),
        same_scale_shown_range(configuration.y_axis, shown_ys_range, plot_height / pixels_per_unit),
    )
end

# The (scaled) `shown_range` of an axis, lengthened to the `span` as Plotly does with the `same_scale` (see
# `same_scale_shown_ranges`).
function same_scale_shown_range(axis_configuration::AxisConfiguration, shown_range::Range, span::Real)::Range
    has_minimum = axis_configuration.scale.minimum !== nothing
    has_maximum = axis_configuration.scale.maximum !== nothing
    if has_minimum && !has_maximum
        return Range(; minimum = shown_range.minimum, maximum = shown_range.minimum + span)
    elseif has_maximum
        return Range(; minimum = shown_range.maximum - span, maximum = shown_range.maximum)
    else
        middle = (shown_range.minimum + shown_range.maximum) / 2
        return Range(; minimum = middle - span / 2, maximum = middle + span / 2)
    end
end

# Make one unit the same length on both axes (see `same_scale`), by Plotly's scale constraints on the `layout` axes.
function set_layout_same_scale!(  # NOFLOSS
    layout::Layout,
    configuration::Union{PointsGraphConfiguration, LineGraphConfiguration, LinesGraphConfiguration},
    scaled_xs_range::Range,
    scaled_ys_range::Range,
)::Nothing
    # An axis with an explicit range keeps it, and Plotly shrinks the plot area along it toward its high side. Otherwise
    # Plotly autoranges it to exactly its computed range, and widens it as needed, keeping a given bound.
    function constrain_axis(
        plotly_axis::AbstractDict,
        axis_configuration::AxisConfiguration,
        scaled_range::Range;
        low_toward::AbstractString,
        high_toward::AbstractString,
    )::Nothing
        has_minimum = axis_configuration.scale.minimum !== nothing
        has_maximum = axis_configuration.scale.maximum !== nothing
        if has_minimum && has_maximum
            plotly_axis[:constrain] = "domain"
            plotly_axis[:constraintoward] = high_toward
        else
            low = plotly_axis_value(axis_configuration.scale, scaled_range.minimum; is_plotly_log = true)
            high = plotly_axis_value(axis_configuration.scale, scaled_range.maximum; is_plotly_log = true)
            plotly_axis[:range] = nothing
            plotly_axis[:autorange] = true
            plotly_axis[:autorangeoptions] = Dict(:include => [low, high], :clipmin => low, :clipmax => high)
            plotly_axis[:constrain] = "range"
            if has_minimum
                plotly_axis[:constraintoward] = low_toward
            elseif has_maximum
                plotly_axis[:constraintoward] = high_toward
            end
        end
        return nothing
    end

    constrain_axis(layout[:xaxis], configuration.x_axis, scaled_xs_range; low_toward = "left", high_toward = "right")
    constrain_axis(layout[:yaxis], configuration.y_axis, scaled_ys_range; low_toward = "bottom", high_toward = "top")
    layout[:yaxis][:scaleanchor] = "x"
    layout[:yaxis][:scaleratio] = 1
    return nothing
end

# With the same scale, explicit ranges on both axes, and a known figure size, lay out the plot area of the `plot_size`
# in the size Plotly would shrink it to, at the left (and the top), and move the side panel to right after it, so the
# excess width ends up past the side panel. The size is known when the figure configuration gives it. It is also known
# in a static figure (the `kind`), which is drawn at its final size. Without a known size, Plotly shrinks the plot area
# itself when it draws the figure. This must be called after the side panel is placed. In a scatter graph, only the
# side panel is anchored at the plot's right edge.
function fit_same_scale_domains!(  # NOFLOSS
    layout::Layout,
    configuration::Union{PointsGraphConfiguration, LineGraphConfiguration, LinesGraphConfiguration};
    plot_size::GenericSize{Float32},
    kind::FigureKind,
)::Nothing
    figure_size = configuration.figure.size
    is_size_known = kind === StaticFigure || (figure_size.width !== nothing && figure_size.height !== nothing)
    if !configuration.same_scale ||
       !is_size_known ||
       configuration.x_axis.scale.minimum === nothing ||
       configuration.x_axis.scale.maximum === nothing ||
       configuration.y_axis.scale.minimum === nothing ||
       configuration.y_axis.scale.maximum === nothing
        return nothing
    end

    plot_width = plot_size.width
    plot_height = plot_size.height
    x_range = dict_value(layout[:xaxis], :range)::Vector{Float32}
    y_range = dict_value(layout[:yaxis], :range)::Vector{Float32}
    x_span = abs(x_range[2] - x_range[1])
    y_span = abs(y_range[2] - y_range[1])
    pixels_per_unit = min(plot_width / x_span, plot_height / y_span)
    # Plotly rejects a domain outside [0, 1], which a rounding error may give (e.g. 1.0000001 for the filled axis).
    x_fraction = clamp(Float32(x_span * pixels_per_unit / plot_width), 0.0f0, 1.0f0)
    y_fraction = clamp(Float32(y_span * pixels_per_unit / plot_height), 0.0f0, 1.0f0)
    layout[:xaxis][:domain] = Float32[0, x_fraction]
    layout[:yaxis][:domain] = Float32[1 - y_fraction, 1]

    # An axis line drawn across the plot, and the titles kept at its edges, are placed in fractions of the whole plot.
    x_position = dict_value(layout[:xaxis], :position)::Maybe{Float32}
    if x_position !== nothing
        layout[:xaxis][:position] = Float32(1 - y_fraction + x_position * y_fraction)
    end
    y_position = dict_value(layout[:yaxis], :position)::Maybe{Float32}
    if y_position !== nothing
        layout[:yaxis][:position] = Float32(y_position * x_fraction)
    end
    for annotation in get(layout, :annotations, [])
        name = dict_value(annotation, :name)
        if name == "xaxis title"
            annotation[:x] = x_fraction / 2
            annotation[:y] = 1 - y_fraction
        elseif name == "yaxis title"
            annotation[:y] = 1 - y_fraction / 2
        end
    end

    if x_fraction < 1
        for (key, value) in pairs(layout)
            if startswith(string(key), "legend") && value isa AbstractDict && dict_value(value, :x) == 1
                value[:x] = x_fraction
            elseif startswith(string(key), "coloraxis") && value isa AbstractDict
                colorbar = dict_value(value, :colorbar)
                if colorbar isa AbstractDict && dict_value(colorbar, :x) == 1
                    colorbar[:x] = x_fraction
                end
            end
        end
        for annotation in get(layout, :annotations, [])
            if dict_value(annotation, :xref) == "paper" && dict_value(annotation, :x) == 1
                annotation[:x] = x_fraction
            end
        end
    end

    return nothing
end

# The data of a scatter graph is drawn in the part of its `data` area which its axes' domains hold in its final
# `layout`. This is all of it, unless `fit_same_scale_domains!` shrank them.
function used_data_rectangle(  # NOFLOSS
    ::Union{PointsGraph, LineGraph, LinesGraph},
    layout::Layout,
    data::PixelRectangle,
)::PixelRectangle
    x_domain = something(dict_value(layout[:xaxis], :domain)::Maybe{Vector{Float32}}, Float32[0, 1])
    y_domain = something(dict_value(layout[:yaxis], :domain)::Maybe{Vector{Float32}}, Float32[0, 1])
    return PixelRectangle(;
        left = data.left + round(Int, x_domain[1] * data.width),
        top = data.top + round(Int, (1 - y_domain[2]) * data.height),
        width = round(Int, (x_domain[2] - x_domain[1]) * data.width),
        height = round(Int, (y_domain[2] - y_domain[1]) * data.height),
    )
end

# The least net data area of a scatter graph. With the `same_scale` and explicit ranges on both axes, the data is drawn
# in the part of the data area whose sides have the ratio of the axes' spans (see `fit_same_scale_domains!`). Then one
# side of the configured `minimal_net_data_size` grows, so that both sides of this part are at least as large.
function least_net_data_size(graph::Union{PointsGraph, LineGraph, LinesGraph})::PixelSize  # NOFLOSS
    configuration = graph.configuration
    minimal_net_data_size = configuration.figure.minimal_net_data_size
    x_scale = configuration.x_axis.scale
    y_scale = configuration.y_axis.scale
    x_minimum = x_scale.minimum
    x_maximum = x_scale.maximum
    y_minimum = y_scale.minimum
    y_maximum = y_scale.maximum
    if !configuration.same_scale ||
       x_minimum === nothing ||
       x_maximum === nothing ||
       y_minimum === nothing ||
       y_maximum === nothing
        return minimal_net_data_size
    end

    x_span =
        abs(scale_axis_value(x_scale, x_maximum; clamp = false) - scale_axis_value(x_scale, x_minimum; clamp = false))
    y_span =
        abs(scale_axis_value(y_scale, y_maximum; clamp = false) - scale_axis_value(y_scale, y_minimum; clamp = false))
    return PixelSize(
        max(minimal_net_data_size.width, ceil(Int, minimal_net_data_size.height * x_span / y_span)),
        max(minimal_net_data_size.height, ceil(Int, minimal_net_data_size.width * y_span / x_span)),
    )
end

# The number of angles tried for each label, spread evenly all around its point, starting at its direction.
const LABEL_ANGLES_COUNT = 24

# The lengths (in pixels) tried for the line from a point to its label, beyond its standoff.
const LABEL_LINE_LENGTHS = (10, 20, 35, 55, 80, 110)

# The shifts tried for each label's box, sideways to its line's direction, in units of the box's own extent sideways: 0
# centers the box on the direction, and 1 or -1 moves it aside so its edge is on the direction.
const LABEL_BOX_SHIFTS = (0, 1, -1)

# The number of each label's cheapest places (by its own costs) which a joint move of two labels tries.
const LABEL_JOINT_PLACES_COUNT = 30

# The costs of placing labels are in units of one hidden pixel. Each pixel of a label's box over another label or over a
# marker costs 1.

# The cost of each pixel of a label's box outside the plot area, where it may cover the tick labels, or be cut off at
# the figure's edge.
const LABEL_OUTSIDE_PIXEL_COST = 2.0

# The cost of each thing a label's line crosses: another label's line, another label's box, or a marker.
const LABEL_LINE_CROSSING_COST = 100.0

# The cost of each degree of turning away from a label's direction.
const LABEL_TURN_COST = 0.5

# The cost of each degree of turning away from up, for a label of `AnyDirection`. It is low, so it only breaks ties.
const LABEL_ANY_TURN_COST = 0.1

# The cost of each pixel of a label's line beyond the shortest length.
const LABEL_LENGTH_COST = 1.0

# The size (in pixels) of the grid cells used to find the markers near a label.
const LABEL_MARKERS_GRID_SIZE = 32

# The most rounds of improving the placement of the labels.
const LABEL_PLACEMENT_MAX_ROUNDS = 20

# The screen angle (in degrees, counterclockwise from the right) of a label's `direction`, for a point at `point_x`,
# `point_y` (in pixels from the top left of the plot area). `AnyDirection`, and a point exactly at the center, on the
# diagonal, or at the corner its direction refers to, get the up direction. This uses `Float64`, as the browser script
# does, so both give identical label offsets.
function label_direction_angle(
    direction::LabelDirection;
    point_x::Real,
    point_y::Real,
    plot_width::Real,
    plot_height::Real,
)::Float64
    if direction == UpDirection || direction == AnyDirection
        return 90.0
    elseif direction == UpRightDirection
        return 45.0
    elseif direction == RightDirection
        return 0.0
    elseif direction == DownRightDirection
        return -45.0
    elseif direction == DownDirection
        return -90.0
    elseif direction == DownLeftDirection
        return -135.0
    elseif direction == LeftDirection
        return 180.0
    elseif direction == UpLeftDirection
        return 135.0
    end

    # Pixels up from the bottom of the plot area, so angles are counterclockwise.
    point_up = Float64(plot_height) - point_y
    if direction == AwayFromCenterDirection || direction == TowardsCenterDirection
        orientation = direction == AwayFromCenterDirection ? 1.0 : -1.0
        delta_x = orientation * (point_x - plot_width / 2)
        delta_y = orientation * (point_up - plot_height / 2)
    elseif direction == AwayFromRisingDiagonalDirection || direction == TowardsRisingDiagonalDirection
        orientation = direction == AwayFromRisingDiagonalDirection ? 1.0 : -1.0
        side = sign(point_up * plot_width - point_x * plot_height)
        delta_x = -orientation * side * plot_height
        delta_y = orientation * side * plot_width
    elseif direction == AwayFromFallingDiagonalDirection || direction == TowardsFallingDiagonalDirection
        orientation = direction == AwayFromFallingDiagonalDirection ? 1.0 : -1.0
        side = sign(point_x * plot_height + point_up * plot_width - plot_width * plot_height)
        delta_x = orientation * side * plot_height
        delta_y = orientation * side * plot_width
    elseif direction == AwayFromTopLeftDirection || direction == TowardsTopLeftDirection
        orientation = direction == AwayFromTopLeftDirection ? 1.0 : -1.0
        delta_x = orientation * point_x
        delta_y = orientation * (point_up - plot_height)
    elseif direction == AwayFromTopRightDirection || direction == TowardsTopRightDirection
        orientation = direction == AwayFromTopRightDirection ? 1.0 : -1.0
        delta_x = orientation * (point_x - plot_width)
        delta_y = orientation * (point_up - plot_height)
    elseif direction == AwayFromBottomLeftDirection || direction == TowardsBottomLeftDirection
        orientation = direction == AwayFromBottomLeftDirection ? 1.0 : -1.0
        delta_x = orientation * point_x
        delta_y = orientation * point_up
    elseif direction == AwayFromBottomRightDirection || direction == TowardsBottomRightDirection
        orientation = direction == AwayFromBottomRightDirection ? 1.0 : -1.0
        delta_x = orientation * (point_x - plot_width)
        delta_y = orientation * point_up
    else
        @assert false "unknown label direction: $(direction)"  # UNTESTED
    end

    if delta_x == 0 && delta_y == 0
        return 90.0
    else
        # Adding zero turns a negative zero into a zero, so straight left is 180 rather than -180.
        return atan(delta_y + 0.0, delta_x + 0.0) * 180 / pi
    end
end

# The offset (`ax`, `ay`, in pixels) of each label's center from its point, where Plotly draws the label's box. Each
# label is next to a point at `x_per_label` and `y_per_label` (in pixels from the top left of the plot area), in the
# `angle_per_label` direction (see `label_direction_angle`). Its box is `width_per_label` by `height_per_label`, and its
# line starts `standoff_per_label` pixels from its point. The markers are circles at `x_per_marker` and `y_per_marker`
# of `radius_per_marker`. The plot area is `plot_width` by `plot_height`.
#
# Each label has a fixed set of candidate places: `LABEL_ANGLES_COUNT` angles all around its point, times the
# `LABEL_LINE_LENGTHS`, times the `LABEL_BOX_SHIFTS` of its box sideways. A place costs 1 for each pixel of its box over
# another label's box or over a marker, and `LABEL_OUTSIDE_PIXEL_COST` for each pixel outside the plot area. A marker
# counts as its bounding square times pi / 4. A place costs `LABEL_LINE_CROSSING_COST` for each thing its line crosses
# (another label's line or box, or a marker), and for each line which crosses its box. It costs its label's
# `turn_cost_per_label` for each degree its line turns from its direction, and `LABEL_LENGTH_COST` for each pixel its
# line is longer than the shortest. The costs are `Float64`, summed in the same order as the browser script does. The
# labels with the fewest places clear of all of these but the turn and the length are placed first, each in its cheapest
# place. Then each round moves each label to its cheapest place. It also moves each pair of labels which interact (see
# `do_labels_interact`) together to their cheapest pair of places, among their `LABEL_JOINT_PLACES_COUNT` cheapest
# places each. This stops when a round changes nothing, or after `LABEL_PLACEMENT_MAX_ROUNDS` rounds. Ties go to the
# earlier label and the earlier place, so the result is deterministic. The browser script does exactly the same.
function place_point_labels(;
    x_per_label::AbstractVector{<:Real},
    y_per_label::AbstractVector{<:Real},
    angle_per_label::AbstractVector{<:Real},
    turn_cost_per_label::AbstractVector{<:Real},
    width_per_label::AbstractVector{<:Real},
    height_per_label::AbstractVector{<:Real},
    standoff_per_label::AbstractVector{<:Real},
    x_per_marker::AbstractVector{<:Real},
    y_per_marker::AbstractVector{<:Real},
    radius_per_marker::AbstractVector{<:Real},
    plot_width::Real,
    plot_height::Real,
)::Tuple{Vector{Int32}, Vector{Int32}}
    n_labels = length(x_per_label)
    @assert length(y_per_label) == n_labels
    @assert length(angle_per_label) == n_labels
    @assert length(turn_cost_per_label) == n_labels
    @assert length(width_per_label) == n_labels
    @assert length(height_per_label) == n_labels
    @assert length(standoff_per_label) == n_labels

    candidates = label_candidates(;
        x_per_label,
        y_per_label,
        angle_per_label,
        turn_cost_per_label,
        width_per_label,
        height_per_label,
        standoff_per_label,
    )
    add_labels_static_costs!(
        candidates;
        x_per_label,
        y_per_label,
        x_per_marker,
        y_per_marker,
        radius_per_marker,
        plot_width,
        plot_height,
    )
    n_candidates = size(candidates.cost_per_candidate_per_label, 1)

    # The index of the place of each label, or 0 if it isn't placed yet.
    place_per_label = zeros(Int, n_labels)

    # The cheapest places of each label by its own costs, which a joint move of two labels tries. The sort is stable,
    # so ties keep the places' order.
    n_joint_places = min(LABEL_JOINT_PLACES_COUNT, n_candidates)
    joint_places_per_label = Vector{Int}[
        sortperm(view(candidates.cost_per_candidate_per_label, :, label_index))[1:n_joint_places] for
        label_index in 1:n_labels
    ]

    n_clear_places_per_label = vec(sum(candidates.is_clear_per_candidate_per_label; dims = 1))
    for label_index in sortperm(n_clear_places_per_label)  # The sort is stable, so ties keep the labels' order.
        place_per_label[label_index] = cheapest_label_place(candidates, place_per_label, label_index)[1]
    end

    for _ in 1:LABEL_PLACEMENT_MAX_ROUNDS
        did_move = false

        for label_index in 1:n_labels
            current_cost = label_place_cost(candidates, place_per_label, label_index, place_per_label[label_index])
            place_index, place_cost = cheapest_label_place(candidates, place_per_label, label_index)
            if place_cost < current_cost
                place_per_label[label_index] = place_index
                did_move = true
            end
        end

        for first_label_index in 1:n_labels
            for second_label_index in (first_label_index + 1):n_labels
                if do_labels_interact(
                    candidates,
                    place_per_label,
                    joint_places_per_label,
                    first_label_index,
                    second_label_index,
                )
                    did_move |= move_labels_together!(
                        candidates,
                        place_per_label,
                        joint_places_per_label,
                        first_label_index,
                        second_label_index,
                    )
                end
            end
        end

        if !did_move
            break
        end
    end

    ax_per_label = Int32[candidates.ax_per_candidate_per_label[place_per_label[index], index] for index in 1:n_labels]
    ay_per_label = Int32[candidates.ay_per_candidate_per_label[place_per_label[index], index] for index in 1:n_labels]
    return (ax_per_label, ay_per_label)
end

# The candidate places of each label (see `place_point_labels`). Each is a row of matrices with a column per label: the
# offset of its box's center from its point (`ax`, `ay`), its box (`left`, `top`, `right`, `bottom`), its line (from
# `line_start_x`, `line_start_y` to `line_end_x`, `line_end_y`), its cost, and whether it is clear of the markers and
# inside the plot area. The cost holds only the turn and length costs, and every place is clear, until
# `add_labels_static_costs!` adds the rest. All are in pixels from the top left of the plot area.
function label_candidates(;
    x_per_label::AbstractVector{<:Real},
    y_per_label::AbstractVector{<:Real},
    angle_per_label::AbstractVector{<:Real},
    turn_cost_per_label::AbstractVector{<:Real},
    width_per_label::AbstractVector{<:Real},
    height_per_label::AbstractVector{<:Real},
    standoff_per_label::AbstractVector{<:Real},
)::NamedTuple
    n_labels = length(x_per_label)
    n_candidates = LABEL_ANGLES_COUNT * length(LABEL_LINE_LENGTHS) * length(LABEL_BOX_SHIFTS)
    angle_step = 360 / LABEL_ANGLES_COUNT
    shortest_line_length = minimum(LABEL_LINE_LENGTHS)

    ax_per_candidate_per_label = Matrix{Int32}(undef, n_candidates, n_labels)
    ay_per_candidate_per_label = Matrix{Int32}(undef, n_candidates, n_labels)
    left_per_candidate_per_label = Matrix{Float64}(undef, n_candidates, n_labels)
    top_per_candidate_per_label = Matrix{Float64}(undef, n_candidates, n_labels)
    right_per_candidate_per_label = Matrix{Float64}(undef, n_candidates, n_labels)
    bottom_per_candidate_per_label = Matrix{Float64}(undef, n_candidates, n_labels)
    line_start_x_per_candidate_per_label = Matrix{Float64}(undef, n_candidates, n_labels)
    line_start_y_per_candidate_per_label = Matrix{Float64}(undef, n_candidates, n_labels)
    line_end_x_per_candidate_per_label = Matrix{Float64}(undef, n_candidates, n_labels)
    line_end_y_per_candidate_per_label = Matrix{Float64}(undef, n_candidates, n_labels)
    cost_per_candidate_per_label = Matrix{Float64}(undef, n_candidates, n_labels)
    is_clear_per_candidate_per_label = fill(true, n_candidates, n_labels)

    for label_index in 1:n_labels
        point_x = Float64(x_per_label[label_index])
        point_y = Float64(y_per_label[label_index])
        half_width = width_per_label[label_index] / 2
        half_height = height_per_label[label_index] / 2
        standoff = Float64(standoff_per_label[label_index])

        candidate_index = 0
        for turn_index in 1:LABEL_ANGLES_COUNT
            # The steps from the direction are 0, -1, 1, -2, 2, ...
            turn_steps = div(turn_index, 2)
            if iseven(turn_index)
                turn_steps = -turn_steps
            end
            radians = (angle_per_label[label_index] + turn_steps * angle_step) * pi / 180
            direction_x = cos(radians)
            direction_y = -sin(radians)
            # The box may slide sideways (across the direction), as far as its own extent across it.
            across_x = -direction_y
            across_y = direction_x
            across_extent = half_width * abs(across_x) + half_height * abs(across_y)

            for line_length in LABEL_LINE_LENGTHS, box_shift in LABEL_BOX_SHIFTS
                candidate_index += 1
                center_distance =
                    standoff + line_length + box_edge_distance(direction_x, direction_y, half_width, half_height)
                ax = round(
                    Int32,
                    center_distance * direction_x + box_shift * across_extent * across_x,
                    RoundNearestTiesUp,
                )
                ay = round(
                    Int32,
                    center_distance * direction_y + box_shift * across_extent * across_y,
                    RoundNearestTiesUp,
                )
                center_x = point_x + ax
                center_y = point_y + ay

                # Plotly draws the line from the point towards the box's center, up to the box's edge.
                offset_length = sqrt(Float64(ax) * ax + Float64(ay) * ay)
                line_direction_x = ax / offset_length
                line_direction_y = ay / offset_length
                edge_distance = box_edge_distance(line_direction_x, line_direction_y, half_width, half_height)

                ax_per_candidate_per_label[candidate_index, label_index] = ax
                ay_per_candidate_per_label[candidate_index, label_index] = ay
                left_per_candidate_per_label[candidate_index, label_index] = center_x - half_width
                top_per_candidate_per_label[candidate_index, label_index] = center_y - half_height
                right_per_candidate_per_label[candidate_index, label_index] = center_x + half_width
                bottom_per_candidate_per_label[candidate_index, label_index] = center_y + half_height
                line_start_x_per_candidate_per_label[candidate_index, label_index] =
                    point_x + standoff * line_direction_x
                line_start_y_per_candidate_per_label[candidate_index, label_index] =
                    point_y + standoff * line_direction_y
                line_end_x_per_candidate_per_label[candidate_index, label_index] =
                    center_x - edge_distance * line_direction_x
                line_end_y_per_candidate_per_label[candidate_index, label_index] =
                    center_y - edge_distance * line_direction_y
                # The turn is of the line (towards the box's center), which a sideways box bends away from the ray.
                line_angle = atan(-Float64(ay), Float64(ax)) * 180 / pi
                turn = abs(mod(line_angle - angle_per_label[label_index] + 180, 360) - 180)
                cost_per_candidate_per_label[candidate_index, label_index] =
                    turn * turn_cost_per_label[label_index] + (line_length - shortest_line_length) * LABEL_LENGTH_COST
            end
        end
    end

    return (;
        ax_per_candidate_per_label,
        ay_per_candidate_per_label,
        left_per_candidate_per_label,
        top_per_candidate_per_label,
        right_per_candidate_per_label,
        bottom_per_candidate_per_label,
        line_start_x_per_candidate_per_label,
        line_start_y_per_candidate_per_label,
        line_end_x_per_candidate_per_label,
        line_end_y_per_candidate_per_label,
        cost_per_candidate_per_label,
        is_clear_per_candidate_per_label,
    )
end

# The distance from the center of a box (of `half_width` and `half_height`) to its edge, in a direction (a unit vector).
function box_edge_distance(direction_x::Real, direction_y::Real, half_width::Real, half_height::Real)::Float64
    if direction_x == 0
        return Float64(half_height)
    elseif direction_y == 0
        return Float64(half_width)
    else
        return min(half_width / abs(direction_x), half_height / abs(direction_y))
    end
end

# Add to the cost of each candidate place of each label the penalties which don't depend on the other labels: its box
# over a marker or outside the plot area, and its line over a marker. A label's own marker, whose center is at its point
# at `x_per_label` and `y_per_label` (to a thousandth of a pixel, since they are computed apart), doesn't count.
function add_labels_static_costs!(
    candidates::NamedTuple;
    x_per_label::AbstractVector{<:Real},
    y_per_label::AbstractVector{<:Real},
    x_per_marker::AbstractVector{<:Real},
    y_per_marker::AbstractVector{<:Real},
    radius_per_marker::AbstractVector{<:Real},
    plot_width::Real,
    plot_height::Real,
)::Nothing
    n_markers = length(x_per_marker)
    @assert length(y_per_marker) == n_markers
    @assert length(radius_per_marker) == n_markers

    # The indices of the markers whose centers are in each grid cell.
    markers_per_cell = Dict{Tuple{Int, Int}, Vector{Int}}()
    for marker_index in 1:n_markers
        cell = (
            floor(Int, x_per_marker[marker_index] / LABEL_MARKERS_GRID_SIZE),
            floor(Int, y_per_marker[marker_index] / LABEL_MARKERS_GRID_SIZE),
        )
        push!(get!(markers_per_cell, cell, Int[]), marker_index)
    end
    largest_radius = n_markers == 0 ? 0.0 : Float64(maximum(radius_per_marker))

    n_candidates, n_labels = size(candidates.cost_per_candidate_per_label)
    for label_index in 1:n_labels
        for candidate_index in 1:n_candidates
            left = candidates.left_per_candidate_per_label[candidate_index, label_index]
            top = candidates.top_per_candidate_per_label[candidate_index, label_index]
            right = candidates.right_per_candidate_per_label[candidate_index, label_index]
            bottom = candidates.bottom_per_candidate_per_label[candidate_index, label_index]
            line_start_x = candidates.line_start_x_per_candidate_per_label[candidate_index, label_index]
            line_start_y = candidates.line_start_y_per_candidate_per_label[candidate_index, label_index]
            line_end_x = candidates.line_end_x_per_candidate_per_label[candidate_index, label_index]
            line_end_y = candidates.line_end_y_per_candidate_per_label[candidate_index, label_index]

            box_area = (right - left) * (bottom - top)
            cost =
                LABEL_OUTSIDE_PIXEL_COST *
                (box_area - overlap_area(left, top, right, bottom, 0, 0, plot_width, plot_height))

            # The line ends at the box, so one search covers both.
            first_cell_x = floor(Int, (min(left, line_start_x) - largest_radius) / LABEL_MARKERS_GRID_SIZE)
            last_cell_x = floor(Int, (max(right, line_start_x) + largest_radius) / LABEL_MARKERS_GRID_SIZE)
            first_cell_y = floor(Int, (min(top, line_start_y) - largest_radius) / LABEL_MARKERS_GRID_SIZE)
            last_cell_y = floor(Int, (max(bottom, line_start_y) + largest_radius) / LABEL_MARKERS_GRID_SIZE)
            for cell_x in first_cell_x:last_cell_x
                for cell_y in first_cell_y:last_cell_y
                    for marker_index in get(markers_per_cell, (cell_x, cell_y), Int[])
                        marker_x = Float64(x_per_marker[marker_index])
                        marker_y = Float64(y_per_marker[marker_index])
                        if abs(marker_x - x_per_label[label_index]) < 1e-3 &&
                           abs(marker_y - y_per_label[label_index]) < 1e-3
                            continue
                        end
                        radius = Float64(radius_per_marker[marker_index])
                        cost +=
                            overlap_area(
                                left,
                                top,
                                right,
                                bottom,
                                marker_x - radius,
                                marker_y - radius,
                                marker_x + radius,
                                marker_y + radius,
                            ) * pi / 4
                        if is_segment_over_circle(
                            line_start_x,
                            line_start_y,
                            line_end_x,
                            line_end_y,
                            marker_x,
                            marker_y,
                            radius,
                        )
                            cost += LABEL_LINE_CROSSING_COST
                        end
                    end
                end
            end

            candidates.cost_per_candidate_per_label[candidate_index, label_index] += cost
            candidates.is_clear_per_candidate_per_label[candidate_index, label_index] = cost == 0
        end
    end

    return nothing
end

# Whether a segment passes over a circle (touching doesn't count).
function is_segment_over_circle(
    start_x::Real,
    start_y::Real,
    end_x::Real,
    end_y::Real,
    center_x::Real,
    center_y::Real,
    radius::Real,
)::Bool
    delta_x = end_x - start_x
    delta_y = end_y - start_y
    squared_length = delta_x^2 + delta_y^2
    if squared_length == 0
        fraction = 0.0
    else
        fraction = clamp(((center_x - start_x) * delta_x + (center_y - start_y) * delta_y) / squared_length, 0, 1)
    end
    nearest_x = start_x + fraction * delta_x
    nearest_y = start_y + fraction * delta_y
    return (nearest_x - center_x)^2 + (nearest_y - center_y)^2 < radius^2
end

# The cheapest place of a label, given the places of the other labels (ignoring those not placed yet), and its cost.
function cheapest_label_place(
    candidates::NamedTuple,
    place_per_label::AbstractVector{<:Integer},
    label_index::Integer,
)::Tuple{Int, Float64}
    n_candidates = size(candidates.cost_per_candidate_per_label, 1)
    best_place_index = 0
    best_cost = Inf
    for place_index in 1:n_candidates
        cost = label_place_cost(candidates, place_per_label, label_index, place_index)
        if cost < best_cost
            best_place_index = place_index
            best_cost = cost
        end
    end
    return (best_place_index, best_cost)
end

# The cost of a label in a place, given the places of the other labels (ignoring those not placed yet).
function label_place_cost(
    candidates::NamedTuple,
    place_per_label::AbstractVector{<:Integer},
    label_index::Integer,
    place_index::Integer,
)::Float64
    cost = candidates.cost_per_candidate_per_label[place_index, label_index]
    for (other_label_index, other_place_index) in enumerate(place_per_label)
        if other_label_index != label_index && other_place_index > 0
            cost += labels_pair_cost(candidates, place_index, label_index, other_place_index, other_label_index)
        end
    end
    return cost
end

# Whether two labels interact: they cost each other something in their current places, or one is in the way of one of
# the other's cheapest places (its `joint_places_per_label`).
function do_labels_interact(
    candidates::NamedTuple,
    place_per_label::AbstractVector{<:Integer},
    joint_places_per_label::AbstractVector{<:AbstractVector{<:Integer}},
    first_label_index::Integer,
    second_label_index::Integer,
)::Bool
    first_place_index = place_per_label[first_label_index]
    second_place_index = place_per_label[second_label_index]
    if labels_pair_cost(candidates, first_place_index, first_label_index, second_place_index, second_label_index) > 0
        return true
    end
    for place_index in joint_places_per_label[first_label_index]
        if labels_pair_cost(candidates, place_index, first_label_index, second_place_index, second_label_index) > 0
            return true
        end
    end
    for place_index in joint_places_per_label[second_label_index]
        if labels_pair_cost(candidates, first_place_index, first_label_index, place_index, second_label_index) > 0
            return true
        end
    end
    return false
end

# Move two labels together to their cheapest pair of places, if it is cheaper than their current places. Each label
# tries its current place and its cheapest places (its `joint_places_per_label`). Return whether they moved.
function move_labels_together!(
    candidates::NamedTuple,
    place_per_label::AbstractVector{<:Integer},
    joint_places_per_label::AbstractVector{<:AbstractVector{<:Integer}},
    first_label_index::Integer,
    second_label_index::Integer,
)::Bool
    current_first_place_index = place_per_label[first_label_index]
    current_second_place_index = place_per_label[second_label_index]
    first_places = vcat([current_first_place_index], joint_places_per_label[first_label_index])
    second_places = vcat([current_second_place_index], joint_places_per_label[second_label_index])

    # The cost of each tried place of each of the two labels, without the cost of the pair itself.
    first_cost_per_place = Float64[
        label_place_cost(candidates, place_per_label, first_label_index, place_index) - labels_pair_cost(
            candidates,
            place_index,
            first_label_index,
            current_second_place_index,
            second_label_index,
        ) for place_index in first_places
    ]
    second_cost_per_place = Float64[
        label_place_cost(candidates, place_per_label, second_label_index, place_index) -
        labels_pair_cost(candidates, place_index, second_label_index, current_first_place_index, first_label_index)
        for place_index in second_places
    ]

    # The current places come first, so they win ties.
    best_first_place_index = current_first_place_index
    best_second_place_index = current_second_place_index
    best_cost = Inf
    for (first_position, first_place_index) in enumerate(first_places)
        for (second_position, second_place_index) in enumerate(second_places)
            cost =
                first_cost_per_place[first_position] +
                second_cost_per_place[second_position] +
                labels_pair_cost(
                    candidates,
                    first_place_index,
                    first_label_index,
                    second_place_index,
                    second_label_index,
                )
            if cost < best_cost
                best_cost = cost
                best_first_place_index = first_place_index
                best_second_place_index = second_place_index
            end
        end
    end

    place_per_label[first_label_index] = best_first_place_index
    place_per_label[second_label_index] = best_second_place_index
    return best_first_place_index != current_first_place_index || best_second_place_index != current_second_place_index
end

# The cost of two labels in their places: the pixels where their boxes overlap, their lines crossing, and each line
# crossing the other's box.
function labels_pair_cost(
    candidates::NamedTuple,
    first_place_index::Integer,
    first_label_index::Integer,
    second_place_index::Integer,
    second_label_index::Integer,
)::Float64
    cost = overlap_area(
        candidates.left_per_candidate_per_label[first_place_index, first_label_index],
        candidates.top_per_candidate_per_label[first_place_index, first_label_index],
        candidates.right_per_candidate_per_label[first_place_index, first_label_index],
        candidates.bottom_per_candidate_per_label[first_place_index, first_label_index],
        candidates.left_per_candidate_per_label[second_place_index, second_label_index],
        candidates.top_per_candidate_per_label[second_place_index, second_label_index],
        candidates.right_per_candidate_per_label[second_place_index, second_label_index],
        candidates.bottom_per_candidate_per_label[second_place_index, second_label_index],
    )
    if do_lines_cross(candidates, first_place_index, first_label_index, second_place_index, second_label_index)
        cost += LABEL_LINE_CROSSING_COST
    end
    if does_line_cross_box(candidates, first_place_index, first_label_index, second_place_index, second_label_index)
        cost += LABEL_LINE_CROSSING_COST
    end
    if does_line_cross_box(candidates, second_place_index, second_label_index, first_place_index, first_label_index)
        cost += LABEL_LINE_CROSSING_COST
    end
    return cost
end

# The area (in square pixels) where two boxes overlap, 0 if they don't (touching doesn't count).
function overlap_area(
    first_left::Real,
    first_top::Real,
    first_right::Real,
    first_bottom::Real,
    second_left::Real,
    second_top::Real,
    second_right::Real,
    second_bottom::Real,
)::Float64
    overlap_width = min(first_right, second_right) - max(first_left, second_left)
    overlap_height = min(first_bottom, second_bottom) - max(first_top, second_top)
    if overlap_width > 0 && overlap_height > 0
        return Float64(overlap_width * overlap_height)
    else
        return 0.0
    end
end

# Whether the lines of two labels in their places cross (touching doesn't count).
function do_lines_cross(
    candidates::NamedTuple,
    first_place_index::Integer,
    first_label_index::Integer,
    second_place_index::Integer,
    second_label_index::Integer,
)::Bool
    first_start_x = candidates.line_start_x_per_candidate_per_label[first_place_index, first_label_index]
    first_start_y = candidates.line_start_y_per_candidate_per_label[first_place_index, first_label_index]
    first_end_x = candidates.line_end_x_per_candidate_per_label[first_place_index, first_label_index]
    first_end_y = candidates.line_end_y_per_candidate_per_label[first_place_index, first_label_index]
    second_start_x = candidates.line_start_x_per_candidate_per_label[second_place_index, second_label_index]
    second_start_y = candidates.line_start_y_per_candidate_per_label[second_place_index, second_label_index]
    second_end_x = candidates.line_end_x_per_candidate_per_label[second_place_index, second_label_index]
    second_end_y = candidates.line_end_y_per_candidate_per_label[second_place_index, second_label_index]
    return turn_sign(first_start_x, first_start_y, first_end_x, first_end_y, second_start_x, second_start_y) *
           turn_sign(first_start_x, first_start_y, first_end_x, first_end_y, second_end_x, second_end_y) < 0 &&
           turn_sign(second_start_x, second_start_y, second_end_x, second_end_y, first_start_x, first_start_y) *
           turn_sign(second_start_x, second_start_y, second_end_x, second_end_y, first_end_x, first_end_y) < 0
end

# The sign of the turn from the segment from (`start_x`, `start_y`) to (`end_x`, `end_y`) towards a point.
function turn_sign(start_x::Real, start_y::Real, end_x::Real, end_y::Real, point_x::Real, point_y::Real)::Float64
    return sign((end_x - start_x) * (point_y - start_y) - (end_y - start_y) * (point_x - start_x))
end

# Whether the line of one label in its place passes through the box of another label in its place (touching doesn't
# count).
function does_line_cross_box(
    candidates::NamedTuple,
    line_place_index::Integer,
    line_label_index::Integer,
    box_place_index::Integer,
    box_label_index::Integer,
)::Bool
    start_x = candidates.line_start_x_per_candidate_per_label[line_place_index, line_label_index]
    start_y = candidates.line_start_y_per_candidate_per_label[line_place_index, line_label_index]
    delta_x = candidates.line_end_x_per_candidate_per_label[line_place_index, line_label_index] - start_x
    delta_y = candidates.line_end_y_per_candidate_per_label[line_place_index, line_label_index] - start_y
    left = candidates.left_per_candidate_per_label[box_place_index, box_label_index]
    top = candidates.top_per_candidate_per_label[box_place_index, box_label_index]
    right = candidates.right_per_candidate_per_label[box_place_index, box_label_index]
    bottom = candidates.bottom_per_candidate_per_label[box_place_index, box_label_index]

    # Clip the line to the box (Liang-Barsky). The part inside the box is from `low_fraction` to `high_fraction`.
    low_fraction = 0.0
    high_fraction = 1.0
    for (delta, distance) in
        ((-delta_x, start_x - left), (delta_x, right - start_x), (-delta_y, start_y - top), (delta_y, bottom - start_y))
        if delta == 0
            if distance <= 0
                return false
            end
        elseif delta < 0
            low_fraction = max(low_fraction, distance / delta)
        else
            high_fraction = min(high_fraction, distance / delta)
        end
    end
    return low_fraction < high_fraction
end

# The padding (in pixels) inside the box of a label, between its text and its border (Plotly's default).
const LABEL_BORDER_PAD = 1

# The width and height (in pixels) of the box Plotly draws for a label of some `text` in the `font` (measured in
# Kaleido's renders). The height is exact. The width rounds the text's width up. For a regular text it is at most 1
# pixel wider than Plotly's, and for a bold or italic text it is at most 1 pixel off either way.
function label_box_size(
    text::AbstractString;
    font::FontConfiguration,
    borderpad::Real,
    borderwidth::Real,
)::Tuple{Float64, Float64}
    frame = 2 * (borderpad + borderwidth)
    size = text_size(text, font)
    return (ceil(size.width) + frame, size.height + frame)
end

# The pixels of the part of an axis `pixels` long which its `domain` (a pair of fractions, or `nothing` for all of it)
# covers.
function domain_pixels(pixels::Real, ::Nothing)::Float64
    return Float64(pixels)
end

function domain_pixels(pixels::Real, domain::AbstractVector{<:Real})::Float64
    return Float64(pixels * (domain[2] - domain[1]))
end

# The keywords of `place_point_labels`, as `point_labels_inputs` gives them.
const PointLabelsPlacement = @NamedTuple{
    x_per_label::Vector{Float64},
    y_per_label::Vector{Float64},
    angle_per_label::Vector{Float64},
    turn_cost_per_label::Vector{Float64},
    width_per_label::Vector{Float64},
    height_per_label::Vector{Float64},
    standoff_per_label::Vector{Float64},
    x_per_marker::Vector{Float64},
    y_per_marker::Vector{Float64},
    radius_per_marker::Vector{Float32},
    plot_width::Float64,
    plot_height::Float64,
}

# The labels of a points graph, and what `place_point_labels` needs to place them. The points have the `scaled_xs`, the
# `scaled_ys`, the `names` and the `label_directions`. The labeled points are those which are shown and have a label
# direction. Their pixels are from the top left of the plot area, whose size is the `plot_size` (in pixels) times the
# domains of the `layout`'s axes. The scaled values map to pixels through the axes' `shown_xs_range` and
# `shown_ys_range`. With the `same_scale`, these are lengthened as Plotly does (see `same_scale_shown_ranges`). The
# markers are those which may be under a label (see `points_markers`). Each label's line starts at the edge of its
# point's marker. Returns the indices of the labeled points, and the keywords of `place_point_labels`.
function point_labels_inputs(;
    graph::PointsGraph,
    scaled_xs::AbstractVector{<:Real},
    scaled_ys::AbstractVector{<:Real},
    names::AbstractVector{<:AbstractString},
    label_directions::AbstractVector{<:Maybe{LabelDirection}},
    shown_xs_range::Range,
    shown_ys_range::Range,
    configured_points::ConfiguredScatters,
    configured_borders::Maybe{ConfiguredScatters},
    markers::ScatterMarkers,
    layout::Layout,
    plot_size::GenericSize{Float32},
)::Tuple{Vector{Int}, PointLabelsPlacement}
    plot_width = domain_pixels(plot_size.width, dict_value(layout[:xaxis], :domain))
    plot_height = domain_pixels(plot_size.height, dict_value(layout[:yaxis], :domain))
    if graph.configuration.same_scale
        shown_xs_range, shown_ys_range =
            same_scale_shown_ranges(graph.configuration, shown_xs_range, shown_ys_range; plot_width, plot_height)
    end

    label_indices = Int[]
    for (index, direction) in enumerate(label_directions)
        if direction !== nothing && prefer_data(configured_points.mask, index, true)
            push!(label_indices, index)
        end
    end

    labels_configuration = graph.configuration.labels
    border = labels_configuration.border
    borderwidth = border.style === nothing ? 0 : something(border.width, 1)

    n_labels = length(label_indices)
    x_per_label = Vector{Float64}(undef, n_labels)
    y_per_label = Vector{Float64}(undef, n_labels)
    angle_per_label = Vector{Float64}(undef, n_labels)
    turn_cost_per_label = Vector{Float64}(undef, n_labels)
    width_per_label = Vector{Float64}(undef, n_labels)
    height_per_label = Vector{Float64}(undef, n_labels)
    standoff_per_label = Vector{Float64}(undef, n_labels)
    x_fractions = range_fractions(Float32[scaled_xs[index] for index in label_indices], shown_xs_range)
    y_fractions = range_fractions(Float32[scaled_ys[index] for index in label_indices], shown_ys_range)
    for (label_index, point_index) in enumerate(label_indices)
        point_x = x_fractions[label_index] * plot_width
        point_y = (1 - y_fractions[label_index]) * plot_height
        x_per_label[label_index] = point_x
        y_per_label[label_index] = point_y
        direction = label_directions[point_index]
        @assert direction !== nothing
        angle_per_label[label_index] = label_direction_angle(direction; point_x, point_y, plot_width, plot_height)
        turn_cost_per_label[label_index] = direction == AnyDirection ? LABEL_ANY_TURN_COST : LABEL_TURN_COST
        width_per_label[label_index], height_per_label[label_index] =
            label_box_size(names[point_index]; labels_configuration.font, borderpad = LABEL_BORDER_PAD, borderwidth)
        standoff_per_label[label_index] = point_marker_radius(configured_points, configured_borders, point_index)
    end

    x_per_marker = Float64.(range_fractions(markers.xs, shown_xs_range)) .* plot_width
    markers_ys = markers.ys
    @assert markers_ys !== nothing
    y_per_marker = (1 .- Float64.(range_fractions(markers_ys, shown_ys_range))) .* plot_height

    return (
        label_indices,
        (;
            x_per_label,
            y_per_label,
            angle_per_label,
            turn_cost_per_label,
            width_per_label,
            height_per_label,
            standoff_per_label,
            x_per_marker,
            y_per_marker,
            radius_per_marker = markers.radii,
            plot_width,
            plot_height,
        ),
    )
end

# The color of the label of each of the `label_indices` points, which is the color Plotly draws the point in. The
# `color_per_point` holds it (see `push_points_traces!`), except for points whose color is a number on a color scale,
# whose color is computed here. A color axis without a color scale of its own uses Plotly's default scale.
function point_label_colors(;
    configured_points::ConfiguredScatters,
    color_per_point::AbstractVector{Maybe{String}},
    label_indices::AbstractVector{<:Integer},
)::Vector{String}
    colors = configured_points.colors
    palette = nothing
    label_colors = String[]
    for index in label_indices
        color = color_per_point[index]
        if color !== nothing
            push!(label_colors, color)
        else
            values = colors.final_colors_values
            range = colors.final_colors_range
            @assert values isa AbstractVector{<:Real}
            @assert range !== nothing
            if palette === nothing
                palette = colors.scaled_colors_palette
                if palette === nothing
                    configured_palette = colors.colors_configuration.palette
                    palette_name = if configured_palette isa AbstractString
                        configured_palette
                    else
                        plotly_default_colors_scale_name(range)
                    end
                    palette =
                        ensure_cached_scale(ValidationContext(["graph.configuration.points.colors"]), palette_name)
                end
            end
            push!(label_colors, plotly_continuous_color(palette, values[index]; range))
        end
    end
    return label_colors
end

# Add to the `layout` an annotation for each of the `label_indices` points (of the `scaled_xs`, the `scaled_ys` and the
# `names`): the point's name in a box, whose center is `ax_per_label` and `ay_per_label` pixels from the point. The
# label's line goes from `standoff_per_label` pixels from the point to the box. Without a line, the box is shifted by
# the same pixels. A `nothing` color of the text, the border or the line is the point's color (`color_per_label`). A
# label hovers as its point does: its point's hover text (of the `hover_per_point`, if any) on its point's color.
function push_point_labels_annotations!(
    layout::Layout;
    graph::PointsGraph,
    scaled_xs::AbstractVector{<:Real},
    scaled_ys::AbstractVector{<:Real},
    names::AbstractVector{<:AbstractString},
    label_indices::AbstractVector{<:Integer},
    standoff_per_label::AbstractVector{<:Real},
    ax_per_label::AbstractVector{<:Integer},
    ay_per_label::AbstractVector{<:Integer},
    color_per_label::AbstractVector{<:AbstractString},
    hover_per_point::Maybe{AbstractVector{<:AbstractString}},
)::Nothing
    labels_configuration = graph.configuration.labels
    border = labels_configuration.border
    line = labels_configuration.line

    if !haskey(layout, :annotations)
        layout[:annotations] = []
    end
    for (label_index, point_index) in enumerate(label_indices)
        point_color = color_per_label[label_index]
        label_font = plotly_font(labels_configuration.font)
        label_font[:color] = something(labels_configuration.color, point_color)
        annotation = Dict{Symbol, Any}(
            :x => scaled_xs[point_index],
            :y => scaled_ys[point_index],
            :xref => "x",
            :yref => "y",
            :text => names[point_index],
            :font => label_font,
            :bgcolor => labels_configuration.background_color,
            :borderpad => LABEL_BORDER_PAD,
        )
        if border.style === nothing
            # Plotly's default border is 1 pixel wide (and transparent), which would make the box larger.
            annotation[:borderwidth] = 0
        else
            annotation[:borderwidth] = something(border.width, 1)
            annotation[:bordercolor] = something(border.color, point_color)
        end
        if line.style === nothing
            annotation[:showarrow] = false
            annotation[:xshift] = ax_per_label[label_index]
            annotation[:yshift] = -ay_per_label[label_index]
        else
            annotation[:showarrow] = true
            annotation[:arrowhead] = 0
            annotation[:ax] = ax_per_label[label_index]
            annotation[:ay] = ay_per_label[label_index]
            annotation[:standoff] = standoff_per_label[label_index]
            annotation[:arrowwidth] = something(line.width, 1)
            annotation[:arrowcolor] = something(line.color, point_color)
        end
        if hover_per_point !== nothing
            # Plotly gives the box a border and text which contrast with its color, as it does for a point.
            annotation[:hovertext] = hover_per_point[point_index]
            annotation[:hoverlabel] = Dict(:bgcolor => point_color)
        end
        push!(layout[:annotations], annotation)
    end

    return nothing
end

# Record in the `layout`'s `meta` what the browser script needs to place the labels again, for the plot area as Plotly
# draws it (see `place_point_labels`). This must be called before `push_point_labels_annotations!`, since it records the
# (0-based) index of the first label's annotation. Each label has its point (of the `scaled_xs` and the `scaled_ys`),
# its direction (of the `label_directions`), its box's size and its standoff (pixels), and the (0-based) index of its
# point's trace (from the `trace_per_point`), whose visibility it follows. Each marker has its center (scaled values)
# and its radius (pixels).
function set_layout_point_labels_meta!(
    layout::Layout;
    graph::PointsGraph,
    scaled_xs::AbstractVector{<:Real},
    scaled_ys::AbstractVector{<:Real},
    label_directions::AbstractVector{<:Maybe{LabelDirection}},
    label_indices::AbstractVector{<:Integer},
    trace_per_point::AbstractVector{Int32},
    markers::ScatterMarkers,
    placement_inputs::PointLabelsPlacement,
)::Nothing
    markers_ys = markers.ys
    @assert markers_ys !== nothing
    layout_meta(layout)[SOME_GRAPHS_LABELS_KEY] = Dict{String, Any}(
        "first_annotation" => length(get(layout, :annotations, [])),
        "has_line" => graph.configuration.labels.line.style !== nothing,
        "x_per_label" => Float64[scaled_xs[index] for index in label_indices],
        "y_per_label" => Float64[scaled_ys[index] for index in label_indices],
        "direction_per_label" => String[string(label_directions[index]) for index in label_indices],
        "width_per_label" => placement_inputs.width_per_label,
        "height_per_label" => placement_inputs.height_per_label,
        "standoff_per_label" => placement_inputs.standoff_per_label,
        "trace_per_label" => Int32[trace_per_point[index] for index in label_indices],
        "x_per_marker" => markers.xs,
        "y_per_marker" => markers_ys,
        "radius_per_marker" => markers.radii,
    )
    return nothing
end

"""
    points_density(;
        points_xs::AbstractVector{<:Real},
        points_ys::AbstractVector{<:Real},
    )::AbstractVector{<:AbstractFloat}

Given a set of point coordinates, compute for each one the density of its environment. This can be used to color the
points by density.
"""
function points_density(;
    points_xs::AbstractVector{<:Real},
    points_ys::AbstractVector{<:Real},
)::AbstractVector{<:AbstractFloat}
    itk = InterpKDE(kde((points_xs, points_ys)))  # NOJET
    return Float32[itk.itp(point_x, point_y) for (point_x, point_y) in zip(points_xs, points_ys)]
end

# The same selection with its X and Y swapped.
function flipped_selection(selection::SelectionData)::SelectionData
    box = selection.box
    polygon = selection.polygon
    if box !== nothing
        x_minimum, x_maximum, y_minimum, y_maximum = box
        return SelectionData(; box = (y_minimum, y_maximum, x_minimum, x_maximum))
    elseif polygon !== nothing
        vertex_type = eltype(polygon)
        flipped_vertex_type = Tuple{fieldtype(vertex_type, 2), fieldtype(vertex_type, 1)}  # NOLINT
        return SelectionData(; polygon = flipped_polygon(flipped_vertex_type, polygon))
    else
        return SelectionData()
    end
end

# The `polygon` with the X and Y of each of its vertices swapped, as a vector of `T`.
function flipped_polygon(::Type{T}, polygon::AbstractVector{<:Tuple{Real, Real}})::Vector{T} where {T <: Tuple}
    return T[(y, x) for (x, y) in polygon]
end

# Each label direction mirrored across the rising diagonal, which is what swapping X and Y does to it. Directions not
# listed are unchanged.
const FLIPPED_LABEL_DIRECTIONS = Dict{LabelDirection, LabelDirection}(
    UpDirection => RightDirection,
    RightDirection => UpDirection,
    DownRightDirection => UpLeftDirection,
    UpLeftDirection => DownRightDirection,
    DownDirection => LeftDirection,
    LeftDirection => DownDirection,
    AwayFromTopLeftDirection => AwayFromBottomRightDirection,
    AwayFromBottomRightDirection => AwayFromTopLeftDirection,
    TowardsTopLeftDirection => TowardsBottomRightDirection,
    TowardsBottomRightDirection => TowardsTopLeftDirection,
)

# The `label_directions` with X and Y swapped (see `FLIPPED_LABEL_DIRECTIONS`).
function flipped_label_directions(
    label_directions::Maybe{AbstractVector{<:Maybe{LabelDirection}}},
)::Maybe{Vector{Maybe{LabelDirection}}}
    if label_directions === nothing
        return nothing
    else
        return Maybe{LabelDirection}[
            direction === nothing ? nothing : get(FLIPPED_LABEL_DIRECTIONS, direction, direction) for
            direction in label_directions
        ]
    end
end

# The `points` data with its label directions flipped (see `flipped_label_directions`), sharing everything else.
function flipped_points(points::PointsData)::PointsData
    return PointsData(;
        colors = points.colors,
        sizes = points.sizes,
        entities = points.entities,
        label_directions = flipped_label_directions(points.label_directions),
    )
end

# The diagonal bands' data flipped across the X = Y line. A band's line is Y = X + offset. The low band is below its
# line, and the high band above it, so the two swap. Each offset is flipped (see `flipped_offset`).
function flipped_diagonal_bands_data(bands::BandsData, is_log::Bool)::BandsData
    return BandsData(;
        low_offset = flipped_offset(bands.high_offset, is_log),
        middle_offset = flipped_offset(bands.middle_offset, is_log),
        high_offset = flipped_offset(bands.low_offset, is_log),
    )
end

# The diagonal bands' configuration flipped across the X = Y line (see `flipped_diagonal_bands_data`). Each band keeps
# its line.
function flipped_diagonal_bands_configuration(bands::BandsConfiguration, is_log::Bool)::BandsConfiguration
    return BandsConfiguration(;
        low = BandConfiguration(; offset = flipped_offset(bands.high.offset, is_log), line = bands.high.line),
        middle = BandConfiguration(; offset = flipped_offset(bands.middle.offset, is_log), line = bands.middle.line),
        high = BandConfiguration(; offset = flipped_offset(bands.low.offset, is_log), line = bands.low.line),
    )
end

# The offset of a diagonal band after swapping X and Y: negated on a linear scale, and inverted on a log scale, where it
# is a fold. It is `0 - offset` rather than `-offset`, so an offset of 0 stays 0 rather than -0.
function flipped_offset(offset::Maybe{Float32}, is_log::Bool)::Maybe{Float32}
    if offset === nothing
        return nothing
    elseif is_log
        return 1 / offset
    else
        return 0 - offset
    end
end

# Whether the diagonal bands of a graph whose X axis has the `x_axis` configuration are on a log scale. Diagonal bands
# need both axes on the same scale.
function is_log_diagonal_bands(x_axis::AxisConfiguration)::Bool
    return x_axis.scale.log_base !== nothing
end

function Common.flip_graph_axes(graph::PointsGraph)::PointsGraph
    is_log = is_log_diagonal_bands(graph.configuration.x_axis)
    return PointsGraph(
        PointsGraphData(;
            figure_title = graph.data.figure_title,
            x = graph.data.y,
            y = graph.data.x,
            points = flipped_points(graph.data.points),
            borders = graph.data.borders,
            edges = graph.data.edges,
            vertical_bands = graph.data.horizontal_bands,
            horizontal_bands = graph.data.vertical_bands,
            diagonal_bands = flipped_diagonal_bands_data(graph.data.diagonal_bands, is_log),
            selection = flipped_selection(graph.data.selection),
        ),
        PointsGraphConfiguration(;
            figure = graph.configuration.figure,
            x_axis = graph.configuration.y_axis,
            y_axis = graph.configuration.x_axis,
            same_scale = graph.configuration.same_scale,
            points = graph.configuration.points,
            points_title = graph.configuration.points_title,
            labels = graph.configuration.labels,
            borders = graph.configuration.borders,
            edges = graph.configuration.edges,
            edges_style = graph.configuration.edges_style,
            edges_over_points = graph.configuration.edges_over_points,
            vertical_bands = graph.configuration.horizontal_bands,
            horizontal_bands = graph.configuration.vertical_bands,
            diagonal_bands = flipped_diagonal_bands_configuration(graph.configuration.diagonal_bands, is_log),
        ),
    )
end

function Common.flip_graph_axes(graph::LineGraph)::LineGraph
    is_log = is_log_diagonal_bands(graph.configuration.x_axis)
    return LineGraph(
        LineGraphData(;
            figure_title = graph.data.figure_title,
            x = graph.data.y,
            y = graph.data.x,
            points = graph.data.points,
            vertical_bands = graph.data.horizontal_bands,
            horizontal_bands = graph.data.vertical_bands,
            diagonal_bands = flipped_diagonal_bands_data(graph.data.diagonal_bands, is_log),
        ),
        LineGraphConfiguration(;
            figure = graph.configuration.figure,
            x_axis = graph.configuration.y_axis,
            y_axis = graph.configuration.x_axis,
            same_scale = graph.configuration.same_scale,
            line = graph.configuration.line,
            show_points = graph.configuration.show_points,
            points_size = graph.configuration.points_size,
            points_color = graph.configuration.points_color,
            points_title = graph.configuration.points_title,
            vertical_bands = graph.configuration.horizontal_bands,
            horizontal_bands = graph.configuration.vertical_bands,
            diagonal_bands = flipped_diagonal_bands_configuration(graph.configuration.diagonal_bands, is_log),
        ),
    )
end

function Common.flip_graph_axes(graph::LinesGraph)::LinesGraph
    is_log = is_log_diagonal_bands(graph.configuration.x_axis)
    return LinesGraph(
        LinesGraphData(;
            figure_title = graph.data.figure_title,
            lines = LineData[
                LineData(;
                    x = line.y,
                    y = line.x,
                    points = line.points,
                    name = line.name,
                    hover = line.hover,
                    is_shown = line.is_shown,
                    color = line.color,
                    width = line.width,
                    style = line.style,
                    points_size = line.points_size,
                    points_color = line.points_color,
                ) for line in graph.data.lines
            ],
            order = graph.data.order,
            vertical_bands = graph.data.horizontal_bands,
            horizontal_bands = graph.data.vertical_bands,
            diagonal_bands = flipped_diagonal_bands_data(graph.data.diagonal_bands, is_log),
        ),
        LinesGraphConfiguration(;
            figure = graph.configuration.figure,
            x_axis = graph.configuration.y_axis,
            y_axis = graph.configuration.x_axis,
            same_scale = graph.configuration.same_scale,
            line = graph.configuration.line,
            show_points = graph.configuration.show_points,
            points_size = graph.configuration.points_size,
            points_color = graph.configuration.points_color,
            points_title = graph.configuration.points_title,
            vertical_bands = graph.configuration.horizontal_bands,
            horizontal_bands = graph.configuration.vertical_bands,
            diagonal_bands = flipped_diagonal_bands_configuration(graph.configuration.diagonal_bands, is_log),
            legend = graph.configuration.legend,
            stacking = graph.configuration.stacking,
        ),
    )
end

function Common.flip_graph_axes!(graph::PointsGraph)::PointsGraph
    is_log = is_log_diagonal_bands(graph.configuration.x_axis)

    data = graph.data
    data.x, data.y = data.y, data.x
    data.vertical_bands, data.horizontal_bands = data.horizontal_bands, data.vertical_bands
    data.diagonal_bands = flipped_diagonal_bands_data(data.diagonal_bands, is_log)
    data.selection = flipped_selection(data.selection)
    data.points.label_directions = flipped_label_directions(data.points.label_directions)

    configuration = graph.configuration
    configuration.x_axis, configuration.y_axis = configuration.y_axis, configuration.x_axis
    configuration.vertical_bands, configuration.horizontal_bands =
        configuration.horizontal_bands, configuration.vertical_bands
    configuration.diagonal_bands = flipped_diagonal_bands_configuration(configuration.diagonal_bands, is_log)

    return graph
end

function Common.flip_graph_axes!(graph::LineGraph)::LineGraph
    is_log = is_log_diagonal_bands(graph.configuration.x_axis)

    data = graph.data
    data.x, data.y = data.y, data.x
    data.vertical_bands, data.horizontal_bands = data.horizontal_bands, data.vertical_bands
    data.diagonal_bands = flipped_diagonal_bands_data(data.diagonal_bands, is_log)

    configuration = graph.configuration
    configuration.x_axis, configuration.y_axis = configuration.y_axis, configuration.x_axis
    configuration.vertical_bands, configuration.horizontal_bands =
        configuration.horizontal_bands, configuration.vertical_bands
    configuration.diagonal_bands = flipped_diagonal_bands_configuration(configuration.diagonal_bands, is_log)

    return graph
end

function Common.flip_graph_axes!(graph::LinesGraph)::LinesGraph
    is_log = is_log_diagonal_bands(graph.configuration.x_axis)

    data = graph.data
    for line in data.lines
        line.x, line.y = line.y, line.x
    end
    data.vertical_bands, data.horizontal_bands = data.horizontal_bands, data.vertical_bands
    data.diagonal_bands = flipped_diagonal_bands_data(data.diagonal_bands, is_log)

    configuration = graph.configuration
    configuration.x_axis, configuration.y_axis = configuration.y_axis, configuration.x_axis
    configuration.vertical_bands, configuration.horizontal_bands =
        configuration.horizontal_bands, configuration.vertical_bands
    configuration.diagonal_bands = flipped_diagonal_bands_configuration(configuration.diagonal_bands, is_log)

    return graph
end

end  # module
