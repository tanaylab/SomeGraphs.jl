"""
Graphs for showing scatter points and/or lines.
"""
module Scatters

import ..Common
import ..SomeGraphsSchema as Schema
import ..Validations.Maybe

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
