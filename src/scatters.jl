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

using ..Common
using ..Validations

import ..SomeGraphsSchema as Schema
import ..Validations.Maybe

# The hand-written `ScattersConfiguration`, which the converter reads. See the generated one.
@kwdef mutable struct ScattersConfiguration <: Validated
    colors::ColorsConfiguration = ColorsConfiguration()
    sizes::SizesConfiguration = SizesConfiguration()
    outline_width::Float32 = 1
    outline_color::String = "white"
end

# The hand-written `LabelDirection`, which the converter reads. See the generated one.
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

# The hand-written `LabelsConfiguration`, which the converter reads. See the generated one.
@kwdef mutable struct LabelsConfiguration <: Validated
    font::FontConfiguration = FontConfiguration(; size = 12, is_bold = true)
    color::Maybe{String} = "black"
    background_color::Maybe{String} = nothing
    border::LineConfiguration = LineConfiguration(; style = nothing)
    line::LineConfiguration = LineConfiguration(; width = 1, color = "grey")
end

# The hand-written `PointsGraphConfiguration`, which the converter reads. See the generated one.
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

# The hand-written `PointsData`, which the converter reads. See the generated one.
@kwdef mutable struct PointsData
    colors::VectorTitledData = VectorTitledData()
    sizes::VectorTitledData = VectorTitledData()
    entities::VectorEntitiesData = VectorEntitiesData()
    label_directions::Maybe{AbstractVector{<:Maybe{LabelDirection}}} = nothing
end

# The hand-written `BordersData`, which the converter reads. See the generated one.
@kwdef mutable struct BordersData
    colors::VectorTitledData = VectorTitledData()
    sizes::VectorTitledData = VectorTitledData()
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}} = nothing
end

# The hand-written `EdgesData`, which the converter reads. See the generated one.
@kwdef mutable struct EdgesData
    points::Maybe{AbstractVector{<:Tuple{Integer, Integer}}} = nothing
    colors::VectorTitledData = VectorTitledData()
    sizes::VectorTitledData = VectorTitledData()
    styles::Maybe{AbstractVector{LineStyle}} = nothing
    entities::VectorEntitiesData = VectorEntitiesData()
end

# The hand-written `SelectionData`, which the converter reads. See the generated one.
@kwdef mutable struct SelectionData
    box::Maybe{Tuple{Float32, Float32, Float32, Float32}} = nothing
    polygon::Maybe{Vector{Tuple{Float32, Float32}}} = nothing
end

# The hand-written `PointsGraphData`, which the converter reads. See the generated one.
@kwdef mutable struct PointsGraphData <: AbstractGraphData
    figure_title::Maybe{String} = nothing
    x::VectorTitledData = VectorTitledData()
    y::VectorTitledData = VectorTitledData()
    points::PointsData = PointsData()
    borders::BordersData = BordersData()
    edges::EdgesData = EdgesData()
    vertical_bands::BandsData = BandsData()
    horizontal_bands::BandsData = BandsData()
    diagonal_bands::BandsData = BandsData()
    selection::SelectionData = SelectionData()
end

# The hand-written `PointsGraph`, which the converter reads. See the generated one.
const PointsGraph = Graph{PointsGraphData, PointsGraphConfiguration}

# The hand-written `LineGraphConfiguration`, which the converter reads. See the generated one.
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

# The hand-written `LineGraphData`, which the converter reads. See the generated one.
@kwdef mutable struct LineGraphData <: AbstractGraphData
    figure_title::Maybe{String} = nothing
    x::VectorTitledData = VectorTitledData()
    y::VectorTitledData = VectorTitledData()
    points::VectorEntitiesData = VectorEntitiesData()
    vertical_bands::BandsData = BandsData()
    horizontal_bands::BandsData = BandsData()
    diagonal_bands::BandsData = BandsData()
end

# The hand-written `LineGraph`, which the converter reads. See the generated one.
const LineGraph = Graph{LineGraphData, LineGraphConfiguration}

# The hand-written `LinesGraphConfiguration`, which the converter reads. See the generated one.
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

# The hand-written `LineData`, which the converter reads. See the generated one.
@kwdef mutable struct LineData <: AbstractPartData
    x::VectorTitledData = VectorTitledData()
    y::VectorTitledData = VectorTitledData()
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

# The hand-written `LinesGraphData`, which the converter reads. See the generated one.
@kwdef mutable struct LinesGraphData <: AbstractGraphData
    figure_title::Maybe{String} = nothing
    lines::Vector{LineData} = LineData[]
    order::Maybe{Vector{Int32}} = nothing
    vertical_bands::BandsData = BandsData()
    horizontal_bands::BandsData = BandsData()
    diagonal_bands::BandsData = BandsData()
end

# The hand-written `LinesGraph`, which the converter reads. See the generated one.
const LinesGraph = Graph{LinesGraphData, LinesGraphConfiguration}

# The same selection with its X and Y swapped.
function flipped_selection(selection::Schema.SelectionData)::Schema.SelectionData
    box = selection.box
    polygon = selection.polygon
    if box !== nothing
        return Schema.SelectionData(; box = Schema.Box(; x0 = box.y0, x1 = box.y1, y0 = box.x0, y1 = box.x1))
    elseif polygon !== nothing
        return Schema.SelectionData(;
            polygon = Schema.Point[Schema.Point(; x = vertex.y, y = vertex.x) for vertex in polygon],
        )
    else
        return Schema.SelectionData()
    end
end

# Each label direction mirrored across the rising diagonal, which is what swapping X and Y does to it. Directions not
# listed are unchanged.
const FLIPPED_LABEL_DIRECTIONS = Dict{Schema.LabelDirection, Schema.LabelDirection}(
    Schema.UpDirection => Schema.RightDirection,
    Schema.RightDirection => Schema.UpDirection,
    Schema.DownRightDirection => Schema.UpLeftDirection,
    Schema.UpLeftDirection => Schema.DownRightDirection,
    Schema.DownDirection => Schema.LeftDirection,
    Schema.LeftDirection => Schema.DownDirection,
    Schema.AwayFromTopLeftDirection => Schema.AwayFromBottomRightDirection,
    Schema.AwayFromBottomRightDirection => Schema.AwayFromTopLeftDirection,
    Schema.TowardsTopLeftDirection => Schema.TowardsBottomRightDirection,
    Schema.TowardsBottomRightDirection => Schema.TowardsTopLeftDirection,
)

# The `label_directions` with X and Y swapped (see `FLIPPED_LABEL_DIRECTIONS`).
function flipped_label_directions(
    label_directions::Maybe{AbstractVector{<:Maybe{Schema.LabelDirection}}},
)::Maybe{Vector{Maybe{Schema.LabelDirection}}}
    if label_directions === nothing
        return nothing
    else
        return Maybe{Schema.LabelDirection}[
            direction === nothing ? nothing : get(FLIPPED_LABEL_DIRECTIONS, direction, direction) for
            direction in label_directions
        ]
    end
end

# The `points` data with its label directions flipped (see `flipped_label_directions`), sharing everything else.
function flipped_points(points::Schema.PointsData)::Schema.PointsData
    return Schema.PointsData(;
        colors = points.colors,
        sizes = points.sizes,
        entities = points.entities,
        label_directions = flipped_label_directions(points.label_directions),
    )
end

# The diagonal bands' data flipped across the X = Y line. A band's line is Y = X + offset. The low band is below its
# line, and the high band above it, so the two swap. Each offset is flipped (see `flipped_offset`).
function flipped_diagonal_bands_data(bands::Schema.BandsData, is_log::Bool)::Schema.BandsData
    return Schema.BandsData(;
        low_offset = flipped_offset(bands.high_offset, is_log),
        middle_offset = flipped_offset(bands.middle_offset, is_log),
        high_offset = flipped_offset(bands.low_offset, is_log),
    )
end

# The diagonal bands' configuration flipped across the X = Y line (see `flipped_diagonal_bands_data`). Each band keeps
# its line.
function flipped_diagonal_bands_configuration(bands::Schema.BandsConfiguration, is_log::Bool)::Schema.BandsConfiguration
    return Schema.BandsConfiguration(;
        low = Schema.BandConfiguration(; offset = flipped_offset(bands.high.offset, is_log), line = bands.high.line),
        middle = Schema.BandConfiguration(;
            offset = flipped_offset(bands.middle.offset, is_log),
            line = bands.middle.line,
        ),
        high = Schema.BandConfiguration(; offset = flipped_offset(bands.low.offset, is_log), line = bands.low.line),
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
function is_log_diagonal_bands(x_axis::Schema.AxisConfiguration)::Bool
    return x_axis.scale.log_base !== nothing
end

function Common.flip_graph_axes(graph::Schema.PointsGraph)::Schema.PointsGraph
    is_log = is_log_diagonal_bands(graph.configuration.x_axis)
    return Schema.PointsGraph(
        Schema.PointsGraphData(;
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
        Schema.PointsGraphConfiguration(;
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

function Common.flip_graph_axes(graph::Schema.LineGraph)::Schema.LineGraph
    is_log = is_log_diagonal_bands(graph.configuration.x_axis)
    return Schema.LineGraph(
        Schema.LineGraphData(;
            figure_title = graph.data.figure_title,
            x = graph.data.y,
            y = graph.data.x,
            points = graph.data.points,
            vertical_bands = graph.data.horizontal_bands,
            horizontal_bands = graph.data.vertical_bands,
            diagonal_bands = flipped_diagonal_bands_data(graph.data.diagonal_bands, is_log),
        ),
        Schema.LineGraphConfiguration(;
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

function Common.flip_graph_axes(graph::Schema.LinesGraph)::Schema.LinesGraph
    is_log = is_log_diagonal_bands(graph.configuration.x_axis)
    return Schema.LinesGraph(
        Schema.LinesGraphData(;
            figure_title = graph.data.figure_title,
            lines = Schema.LineData[
                Schema.LineData(;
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
        Schema.LinesGraphConfiguration(;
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

function Common.flip_graph_axes!(graph::Schema.PointsGraph)::Schema.PointsGraph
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

function Common.flip_graph_axes!(graph::Schema.LineGraph)::Schema.LineGraph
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

function Common.flip_graph_axes!(graph::Schema.LinesGraph)::Schema.LinesGraph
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
