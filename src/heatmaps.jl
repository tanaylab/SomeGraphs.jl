"""
Graphs for showing a 2D matrix.
"""
module Heatmaps

import ..Common
import ..SomeGraphsSchema as Schema
import ..SomeGraphsSchema.heatmap_cell_size_body
import ..SomeGraphsSchema.heatmap_data_size_body
import ..Validations.Maybe
import ..Validations.ValidationContext
import ..Validations.validate_is_above

# The body of the schema's `heatmap_data_size`.
function heatmap_data_size_body(graph::Schema.HeatmapGraph; cell_size::Schema.MaybeFloatSize)::Schema.MaybePixelSize
    # The columns lie along the horizontal axis, and the rows along the vertical one.
    return Schema.MaybePixelSize(;
        width = side_data_pixels("width", cell_size.width, Schema.columns_side(graph)),
        height = side_data_pixels("height", cell_size.height, Schema.rows_side(graph)),
    )
end

# The body of the schema's `heatmap_cell_size`.
function heatmap_cell_size_body(graph::Schema.HeatmapGraph; data_size::Schema.PixelSize)::Schema.FloatSize
    columns_n_shown_entries, columns_gap_pixels = side_extent(Schema.columns_side(graph))
    rows_n_shown_entries, rows_gap_pixels = side_extent(Schema.rows_side(graph))
    validate_is_above(ValidationContext(["data_size", "width"]), data_size.width, columns_gap_pixels)
    validate_is_above(ValidationContext(["data_size", "height"]), data_size.height, rows_gap_pixels)
    return Schema.FloatSize(;
        width = Float32((data_size.width - columns_gap_pixels) / columns_n_shown_entries),
        height = Float32((data_size.height - rows_gap_pixels) / rows_n_shown_entries),
    )
end

# The pixels of the data area along the `dimension` of a `side` whose shown entries have the `cell_size`, or `nothing`
# if the `cell_size` is `nothing`.
function side_data_pixels(::AbstractString, ::Nothing, ::Schema.HeatmapSide)::Nothing
    return nothing
end

function side_data_pixels(dimension::AbstractString, cell_size::Real, side::Schema.HeatmapSide)::Int
    validate_is_above(ValidationContext(["cell_size", dimension]), cell_size, 0)
    n_shown_entries, gap_pixels = side_extent(side)
    # A cell size computed by `heatmap_cell_size` is a `Float32`, whose rounding error would make `ceil` add a whole
    # pixel to the data size it came from, so the pixels are rounded to a hundredth first.
    return ceil(Int, round(Float64(cell_size) * n_shown_entries + gap_pixels; digits = 2))
end

# The number of the shown entries of a `side` of a heatmap, and the pixels of the gaps between their groups, as its
# placement orders them. Placing the side validates the graph, so its matrix is there.
function side_extent(side::Schema.HeatmapSide)::Tuple{Int, Int}
    order = Schema.side_placement(side).order
    data = Schema.side_data(side)
    configuration = Schema.side_configuration(side)
    mask = data.entities.mask
    n_entries = side_length(side.graph.data.entries.matrix::AbstractMatrix, side.is_rows)
    n_shown_entries = mask === nothing ? n_entries : n_shown(mask)
    shown_order = mask === nothing ? order : filter(index -> mask[index], order)
    gap_pixels = total_gap_pixels(
        shown_order,
        configuration.groups_gap > 0 ? data.arrangement.groups.vector : nothing,
        configuration.groups_gap,
        configuration.subgroups_gap > 0 ? data.arrangement.subgroups.vector : nothing,
        configuration.subgroups_gap,
    )
    return (n_shown_entries, gap_pixels)
end

# The number of the entries of a side of the `matrix`: its rows, or its columns. A function barrier for its type.
function side_length(matrix::AbstractMatrix, is_rows::Bool)::Int
    return size(matrix, is_rows ? 1 : 2)
end

# The number of entries a `mask` shows. A function barrier for its type.
function n_shown(mask::AbstractVector{Bool})::Int
    return count(mask)
end

# The pixels of the gaps between the shown entries of a side, in the `order` they are shown in. The `groups` and the
# `subgroups` are vectors, or `nothing` if their gap isn't counted. A boundary between the `groups` is also a boundary
# between the `subgroups`, and gets the groups' gap.
function total_gap_pixels(
    order::AbstractVector{<:Integer},
    groups::Maybe{AbstractVector},
    groups_gap::Integer,
    subgroups::Maybe{AbstractVector},
    subgroups_gap::Integer,
)::Int
    total = 0
    for position in 2:length(order)
        previous_index = order[position - 1]
        entry_index = order[position]
        if groups !== nothing && groups[entry_index] != groups[previous_index]
            total += groups_gap
        elseif subgroups !== nothing && subgroups[entry_index] != subgroups[previous_index]
            total += subgroups_gap
        end
    end
    return total
end

# The data of a side, moved to the other side of the graph (that is, with its `arrange_by` matrix transposed).
function flipped_side_data(side::Schema.HeatmapSideData)::Schema.HeatmapSideData
    arrangement = side.arrangement
    return Schema.HeatmapSideData(;
        entities = side.entities,
        arrangement = Schema.ArrangementData(;
            hclust = arrangement.hclust,
            groups = arrangement.groups,
            subgroups = arrangement.subgroups,
            order_by = arrangement.order_by,
            arrange_by = arrangement.arrange_by === nothing ? nothing : transpose(arrangement.arrange_by),
        ),
        annotations = side.annotations,
        annotations_order = side.annotations_order,
    )
end

# A cells' hover `line` with its rows and columns swapped, as a zero-copy view (`transpose` for numbers,
# `PermutedDimsArray` for anything else).
function flipped_hover_line(line::Schema.MatrixHoverTexts)::Schema.MatrixHoverTexts
    return Schema.MatrixHoverTexts(; texts = PermutedDimsArray(line.texts, (2, 1)))
end

function flipped_hover_line(line::Schema.MatrixHoverValues)::Schema.MatrixHoverValues
    values = line.values
    flipped_values = values isa AbstractMatrix{<:Real} ? transpose(values) : PermutedDimsArray(values, (2, 1))
    return Schema.MatrixHoverValues(; values = flipped_values, title = line.title, hover_format = line.hover_format)
end

function Common.flip_graph_axes(graph::Schema.HeatmapGraph)::Schema.HeatmapGraph
    entries = graph.data.entries
    cells = graph.data.cells
    return Schema.HeatmapGraph(
        Schema.HeatmapGraphData(;
            figure_title = graph.data.figure_title,
            entries = Schema.MatrixTitledData(;
                matrix = entries.matrix === nothing ? nothing : transpose(entries.matrix),
                title = entries.title,
            ),
            cells = Schema.MatrixEntitiesData(;
                hover_lines = Schema.MatrixHoverLine[flipped_hover_line(line) for line in cells.hover_lines],
            ),
            rows = flipped_side_data(graph.data.columns),
            columns = flipped_side_data(graph.data.rows),
        ),
        Schema.HeatmapGraphConfiguration(;
            figure = graph.configuration.figure,
            entries = graph.configuration.entries,
            rows = graph.configuration.columns,
            columns = graph.configuration.rows,
            origin = graph.configuration.origin,
        ),
    )
end

function Common.flip_graph_axes!(graph::Schema.HeatmapGraph)::Schema.HeatmapGraph
    data = graph.data
    data.entries.matrix = data.entries.matrix === nothing ? nothing : transpose(data.entries.matrix)
    data.cells.hover_lines = Schema.MatrixHoverLine[flipped_hover_line(line) for line in data.cells.hover_lines]
    data.rows, data.columns = data.columns, data.rows
    for side in (data.rows, data.columns)
        arrangement = side.arrangement
        if arrangement.arrange_by !== nothing
            arrangement.arrange_by = transpose(arrangement.arrange_by)
        end
    end

    configuration = graph.configuration
    configuration.rows, configuration.columns = configuration.columns, configuration.rows

    return graph
end

end
