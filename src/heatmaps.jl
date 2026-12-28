"""
Graphs for showing a 2D matrix.
"""
module Heatmaps

export AverageLinkage
export BandedAntiRobinsonTreeReorder
export ClusteredTree
export CompleteLinkage
export EntriesConfiguration
export EntriesTicks
export EntryOrder
export GivenOrder
export GivenTree
export GivenTreeOrder
export graph_placement
export GroupsTicks
export GruvaeusWainerTreeReorder
export heatmap_cell_size
export heatmap_data_size
export HeatmapBottomLeft
export HeatmapBottomRight
export HeatmapGraph
export HeatmapGraphConfiguration
export HeatmapGraphData
export HeatmapGraphPlacement
export HeatmapLinkage
export HeatmapOrigin
export HeatmapSideConfiguration
export HeatmapSideData
export HeatmapTopLeft
export HeatmapTopRight
export OrderSource
export OrderTree
export RCompatibleTreeReorder
export reset_placement!
export reuse_placement!
export SameOrder
export SameTree
export SingleLinkage
export SlantedOrder
export SlantedPreSquaredOrder
export SubgroupsTicks
export TicksSource
export TreeSource
export WardLinkage
export WardPreSquaredLinkage

using ..Common
using ..Utilities
using ..Validations

using Clustering
using Distances
using Slanter

import ..SomeGraphsSchema as Schema
import ..Utilities.PixelsSpent
import ..Utilities.with_field
import ..Validations.Maybe

# The hand-written `TicksSource`, which the converter reads. See the generated one.
@enum TicksSource EntriesTicks GroupsTicks SubgroupsTicks

# The hand-written `TreeSource`, which the converter reads. See the generated one.
@enum TreeSource GivenTree ClusteredTree OrderTree SameTree

# The hand-written `OrderSource`, which the converter reads. See the generated one.
@enum OrderSource begin
    GivenTreeOrder
    BandedAntiRobinsonTreeReorder
    GruvaeusWainerTreeReorder
    RCompatibleTreeReorder
    GivenOrder
    EntryOrder
    SlantedOrder
    SlantedPreSquaredOrder
    SameOrder
end

# The hand-written `HeatmapLinkage`, which the converter reads. See the generated one.
@enum HeatmapLinkage SingleLinkage AverageLinkage CompleteLinkage WardLinkage WardPreSquaredLinkage

# The hand-written `HeatmapOrigin`, which the converter reads. See the generated one.
@enum HeatmapOrigin HeatmapTopLeft HeatmapTopRight HeatmapBottomLeft HeatmapBottomRight

# The hand-written `HeatmapGraphPlacement`, which the converter reads. See the generated one.
struct HeatmapGraphPlacement
    rows::SidePlacement
    columns::SidePlacement
end

# The hand-written `HeatmapSideConfiguration`, which the converter reads. See the generated one.
@kwdef mutable struct HeatmapSideConfiguration <: Validated
    title::Maybe{String} = nothing
    title_font::FontConfiguration = FontConfiguration(; size = 14, is_bold = true)
    show_ticks::Bool = true
    ticks_angle::Maybe{Float32} = nothing
    ticks_font::FontConfiguration = FontConfiguration(; size = 12)
    alternate_names::Bool = false
    ticks_source::TicksSource = EntriesTicks
    annotations::AnnotationSize = AnnotationSize()
    annotations_font::FontConfiguration = FontConfiguration(; size = 12, is_bold = true)
    tree_source::Maybe{TreeSource} = nothing
    order_source::Maybe{OrderSource} = nothing
    linkage::Maybe{HeatmapLinkage} = nothing
    metric::Maybe{PreMetric} = nothing
    include_hidden::Bool = true
    groups_gap::Int = 5
    subgroups_gap::Int = 0
    dendogram_size::Int = 0
    dendogram_line::LineConfiguration = LineConfiguration()
    max_entries_per_pixel::Int = 10
end

# The hand-written `EntriesConfiguration`, which the converter reads. See the generated one.
@kwdef mutable struct EntriesConfiguration <: Validated
    colors::ColorsConfiguration = ColorsConfiguration()
end

# The hand-written `HeatmapGraphConfiguration`, which the converter reads. See the generated one.
@kwdef mutable struct HeatmapGraphConfiguration <: AbstractGraphConfiguration
    figure::FigureConfiguration = FigureConfiguration()
    entries::EntriesConfiguration = EntriesConfiguration()
    rows::HeatmapSideConfiguration = HeatmapSideConfiguration()
    columns::HeatmapSideConfiguration = HeatmapSideConfiguration()
    origin::HeatmapOrigin = HeatmapBottomLeft
    final_placement::Maybe{HeatmapGraphPlacement} = nothing
end

# The hand-written `HeatmapSideData`, which the converter reads. See the generated one.
@kwdef mutable struct HeatmapSideData
    entities::VectorEntitiesData = VectorEntitiesData()
    arrangement::ArrangementData = ArrangementData()
    annotations::Vector{AnnotationData} = AnnotationData[]
    annotations_order::Maybe{Vector{Int32}} = nothing
end

# The hand-written `HeatmapGraphData`, which the converter reads. See the generated one.
@kwdef mutable struct HeatmapGraphData <: AbstractGraphData
    figure_title::Maybe{String} = nothing
    entries::MatrixTitledData = MatrixTitledData()
    cells::MatrixEntitiesData = MatrixEntitiesData()
    rows::HeatmapSideData = HeatmapSideData()
    columns::HeatmapSideData = HeatmapSideData()
end

# The hand-written `HeatmapGraph`, which the converter reads. See the generated one.
const HeatmapGraph = Graph{HeatmapGraphData, HeatmapGraphConfiguration}

# The entries values of a validated heatmap graph.
function entries_values(graph::HeatmapGraph)::AbstractMatrix{<:Real}
    values = graph.data.entries.matrix
    @assert values !== nothing
    return values
end

# The values a side without an `arrange_by` is clustered and slanted by: the entries values as their colors show them.
# With a `log_base`, these are the logs of the values plus the `log_regularization`.
function arranging_values(graph::HeatmapGraph)::AbstractMatrix{<:Real}
    values = entries_values(graph)
    scale = graph.configuration.entries.colors.scale
    if scale.log_base === Log2Base
        return log2.(values .+ scale.log_regularization)
    elseif scale.log_base === Log10Base
        return log10.(values .+ scale.log_regularization)
    else
        return values
    end
end

# The resolved sources of the layout of a side. The tree source is `nothing` when no tree is needed.
struct SideSources
    tree_source::Maybe{TreeSource}
    order_source::OrderSource
end

# Whether an order source is a tree-reorder: the leaves of the tree after its branches are reordered.
function is_tree_reorder(order_source::OrderSource)::Bool
    return order_source in (BandedAntiRobinsonTreeReorder, GruvaeusWainerTreeReorder, RCompatibleTreeReorder)
end

# Whether an order source is the leaves of the tree, so it needs a tree.
function is_tree_order(order_source::OrderSource)::Bool
    return order_source == GivenTreeOrder || is_tree_reorder(order_source)
end

# Whether an order source names a target order that is slanted.
function is_slanted_order(order_source::OrderSource)::Bool
    return order_source in (SlantedOrder, SlantedPreSquaredOrder)
end

# Whether a side slants the entries on its own, against the final order of the other side. This is the case when it
# has no `arrange_by`, isn't slanted together with the other side (which slants the entries too), and doesn't share
# its order with it.
function is_entries_slant_following(
    side_data::HeatmapSideData,
    sources::SideSources,
    other_side_data::HeatmapSideData,
    other_sources::SideSources,
)::Bool
    return is_slanted_order(sources.order_source) &&
           side_data.arrangement.arrange_by === nothing &&
           other_sources.order_source != SameOrder &&
           !(is_slanted_order(other_sources.order_source) && other_side_data.arrangement.arrange_by === nothing)
end

# The order of the entries of a side given in its data: the `order` of its entities, or else its `order_by` values,
# sorted (`sortperm` is stable, so equal values keep the order of their entries).
function given_entities_order(side_data::HeatmapSideData)::Maybe{AbstractVector{<:Integer}}
    order_by = numeric_values(side_data.arrangement.order_by)
    if order_by === nothing
        return side_data.entities.order
    else
        return sorted_order(order_by)
    end
end

# The order which sorts `values` (stably). A function barrier for their type.
function sorted_order(values::AbstractVector{<:Real})::Vector{Int}
    return sortperm(values)
end

# Resolve the sources of the layout of a side, inferring the unspecified ones from what is given as described in
# `HeatmapSideConfiguration`. This does not validate the result against the data; `validate_graph` does.
function side_sources(side_data::HeatmapSideData, side_configuration::HeatmapSideConfiguration)::SideSources
    is_order_given = side_data.entities.order !== nothing || side_data.arrangement.order_by.vector !== nothing
    is_hclust_given = side_data.arrangement.hclust !== nothing
    tree_source = side_configuration.tree_source
    order_source = side_configuration.order_source

    if order_source === nothing
        if is_order_given
            order_source = GivenOrder
        elseif tree_source == SameTree
            order_source = SameOrder
        elseif tree_source == GivenTree || is_hclust_given
            order_source = GivenTreeOrder
        elseif tree_source == ClusteredTree || (tree_source != OrderTree && side_configuration.dendogram_size > 0)
            order_source = GruvaeusWainerTreeReorder
        else
            order_source = EntryOrder
        end
    end

    if tree_source === nothing &&
       (side_configuration.dendogram_size > 0 || is_hclust_given || is_tree_order(order_source))
        if is_hclust_given
            tree_source = GivenTree
        elseif order_source == SameOrder
            tree_source = SameTree
        elseif is_tree_order(order_source)
            tree_source = ClusteredTree
        else
            tree_source = OrderTree
        end
    end

    return SideSources(tree_source, order_source)
end

# The specified source of a side which copies from the other side, as `field: value` for error messages, if any. An
# inferred `SameOrder` or `SameTree` always comes with a specified one.
function same_source(side_configuration::HeatmapSideConfiguration)::Maybe{String}
    if side_configuration.order_source == SameOrder
        return "order_source: SameOrder"
    elseif side_configuration.tree_source == SameTree
        return "tree_source: SameTree"
    else
        return nothing
    end
end

# Whether the clustering of a side leaves out its hidden entries. A given tree covers all of them, so it is used as is.
function is_clustering_shown(side_data::HeatmapSideData, side_configuration::HeatmapSideConfiguration)::Bool
    return !side_configuration.include_hidden &&
           side_data.entities.mask !== nothing &&
           side_data.arrangement.hclust === nothing
end

# The masks which cut the rows and the columns (see `HeatmapSideConfiguration`), or `nothing` for a side which isn't
# cut. A side copying the order or tree of the other one is cut (and completed) exactly as the side it copies from; its
# own mask only matters when it is displayed.
function placement_masks(
    graph::HeatmapGraph,
)::Tuple{Maybe{Union{AbstractVector{Bool}, BitVector}}, Maybe{Union{AbstractVector{Bool}, BitVector}}}
    rows_mask = is_clustering_shown(graph.data.rows, graph.configuration.rows) ? graph.data.rows.entities.mask : nothing
    columns_mask = if is_clustering_shown(graph.data.columns, graph.configuration.columns)
        graph.data.columns.entities.mask
    else
        nothing
    end

    if same_source(graph.configuration.rows) !== nothing
        rows_mask = columns_mask
    elseif same_source(graph.configuration.columns) !== nothing
        columns_mask = rows_mask
    end

    return (rows_mask, columns_mask)
end

# The data of a side restricted to its shown entries, for clustering them alone: the shown entries of the given order
# (by the `order` or the `order_by`), the groups and subgroups, and the matching dimension of the `arrange_by` matrix.
# Nothing else takes part in the clustering.
function shown_side_data(
    side::HeatmapSideData,
    mask::Union{AbstractVector{Bool}, BitVector},
    dimension::Integer,
)::HeatmapSideData
    order = given_entities_order(side)
    if order !== nothing
        shown_positions = cumsum(mask)
        order = Int32[shown_positions[index] for index in order if mask[index]]
    end

    arrange_by = side.arrangement.arrange_by
    if arrange_by !== nothing
        arrange_by = dimension == 1 ? arrange_by[mask, :] : arrange_by[:, mask]
    end

    return HeatmapSideData(;
        entities = VectorEntitiesData(; order),
        arrangement = ArrangementData(;
            groups = VectorOnlyData(; vector = masked_values(side.arrangement.groups.vector, mask, nothing)),
            subgroups = VectorOnlyData(; vector = masked_values(side.arrangement.subgroups.vector, mask, nothing)),
            arrange_by,
        ),
    )
end

# The order of a side clustered without its hidden entries, extended to all the entries: the shown ones in their order,
# then the hidden ones.
function all_entries_order(
    order::AbstractVector{<:Integer},
    mask::Union{AbstractVector{Bool}, BitVector},
)::AbstractVector{<:Integer}
    return vcat(findall(mask)[order], findall(map(!, mask)))
end

# The tree of a side clustered without its hidden entries, extended to all the entries: the leaves renumbered back to
# the entries they stand for, and each hidden entry joined to the root at the height of the tree, so the order of the
# tree is the order above.
function all_entries_hclust(clusters::Hclust, mask::Union{AbstractVector{Bool}, BitVector})::Hclust
    shown_indices = findall(mask)

    merges = copy(clusters.merges)
    is_leaf = merges .< 0
    merges[is_leaf] .= .-shown_indices[.-merges[is_leaf]]

    heights = copy(clusters.heights)
    top_height = isempty(heights) ? zero(eltype(heights)) : maximum(heights)
    root = isempty(heights) ? -shown_indices[1] : length(heights)
    for hidden_index in findall(map(!, mask))
        merges = vcat(merges, [root -hidden_index])
        push!(heights, top_height)
        root = length(heights)
    end

    return Hclust(merges, heights, all_entries_order(clusters.order, mask), clusters.linkage)
end

# The placement of the shown entries of a side, from its placement of all of them: the inverse of `all_entries_order`
# and `all_entries_hclust`. Without a `placement` there is none, and without a `mask` it is the same.
function shown_side_placement(
    placement::Maybe{SidePlacement},
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}},
)::Maybe{SidePlacement}
    if placement === nothing || mask === nothing
        return placement
    end

    shown_position_per_entry = cumsum(mask)
    order = Int[shown_position_per_entry[entry] for entry in placement.order if mask[entry]]  # `Hclust` takes `Int`.
    clusters = placement.hclust
    if clusters !== nothing
        n_merges = length(order) - 1
        merges = clusters.merges[1:n_merges, :]
        is_leaf = merges .< 0
        merges[is_leaf] .= .-shown_position_per_entry[.-merges[is_leaf]]
        clusters = Hclust(merges, clusters.heights[1:n_merges], order, clusters.linkage)
    end
    return SidePlacement(order, clusters)
end

# The placement of the rows and the columns of a graph. A side with a `reused` placement keeps it (see
# `reuse_placement!`).
function compute_heatmap_placement(
    graph::HeatmapGraph;
    reused_rows::Maybe{SidePlacement} = nothing,
    reused_columns::Maybe{SidePlacement} = nothing,
)::HeatmapGraphPlacement
    rows_mask, columns_mask = placement_masks(graph)
    if rows_mask === nothing && columns_mask === nothing
        return compute_clustered_placement(graph; reused_rows, reused_columns)  # NOJET
    end

    values = entries_values(graph)
    clustered_graph = HeatmapGraph(
        HeatmapGraphData(;
            entries = MatrixTitledData(
                values[rows_mask === nothing ? (:) : rows_mask, columns_mask === nothing ? (:) : columns_mask],
            ),
            rows = rows_mask === nothing ? graph.data.rows : shown_side_data(graph.data.rows, rows_mask, 1),
            columns = if columns_mask === nothing
                graph.data.columns
            else
                shown_side_data(graph.data.columns, columns_mask, 2)
            end,
        ),
        shown_entries_configuration(graph),
    )
    clustered_placement = compute_clustered_placement(
        clustered_graph;
        reused_rows = shown_side_placement(reused_rows, rows_mask),
        reused_columns = shown_side_placement(reused_columns, columns_mask),
    )
    rows_sources = side_sources(graph.data.rows, graph.configuration.rows)
    columns_sources = side_sources(graph.data.columns, graph.configuration.columns)

    rows_order = clustered_placement.rows.order
    rows_hclust = clustered_placement.rows.hclust
    if rows_mask !== nothing
        rows_order = all_entries_side_order(graph.data.rows, rows_sources, rows_order, rows_hclust, rows_mask)
        rows_hclust = rows_hclust === nothing ? nothing : all_entries_hclust(rows_hclust, rows_mask)
    end

    columns_order = clustered_placement.columns.order
    columns_hclust = clustered_placement.columns.hclust
    if columns_mask !== nothing
        columns_order =
            all_entries_side_order(graph.data.columns, columns_sources, columns_order, columns_hclust, columns_mask)
        columns_hclust = columns_hclust === nothing ? nothing : all_entries_hclust(columns_hclust, columns_mask)
    end

    # A reused side keeps its placement as is.
    if reused_rows !== nothing
        rows_order, rows_hclust = reused_rows.order, reused_rows.hclust
    end
    if reused_columns !== nothing
        columns_order, columns_hclust = reused_columns.order, reused_columns.hclust
    end

    if rows_sources.order_source == SameOrder
        rows_order, rows_hclust = copied_order_side_placement(graph.data.rows, rows_order, rows_hclust, columns_order)
    elseif columns_sources.order_source == SameOrder
        columns_order, columns_hclust =
            copied_order_side_placement(graph.data.columns, columns_order, columns_hclust, rows_order)
    end

    return HeatmapGraphPlacement(SidePlacement(rows_order, rows_hclust), SidePlacement(columns_order, columns_hclust))
end

# The configuration for placing the shown entries of a graph. A side copying the order of the other one by its own
# given tree is cut as the side it copies, but its tree isn't, so it is placed here without a tree (see
# `copied_order_side_placement`).
function shown_entries_configuration(graph::HeatmapGraph)::HeatmapGraphConfiguration
    configuration = graph.configuration
    if is_order_copied_by_given_tree(graph.data.rows, configuration.rows)
        configuration = with_field(configuration, :rows, treeless_side_configuration(configuration.rows))
    elseif is_order_copied_by_given_tree(graph.data.columns, configuration.columns)
        configuration = with_field(configuration, :columns, treeless_side_configuration(configuration.columns))
    end
    return configuration
end

# Whether a side copies the order of the other one by its own given tree.
function is_order_copied_by_given_tree(side_data::HeatmapSideData, side_configuration::HeatmapSideConfiguration)::Bool
    return side_data.arrangement.hclust !== nothing && side_configuration.order_source == SameOrder
end

# The configuration of a side which needs no tree.
function treeless_side_configuration(side_configuration::HeatmapSideConfiguration)::HeatmapSideConfiguration
    return with_field(with_field(side_configuration, :tree_source, nothing), :dendogram_size, 0)
end

# The placement of a side copying the order of the other one, once the other side is placed with all its entries. A
# side without a tree copies all of that order. A side with its own given tree reorders that tree by it.
function copied_order_side_placement(
    side_data::HeatmapSideData,
    order::AbstractVector{<:Integer},
    clusters::Maybe{Hclust},
    other_order::AbstractVector{<:Integer},
)::Tuple{AbstractVector{<:Integer}, Maybe{Hclust}}
    given_clusters = side_data.arrangement.hclust
    if given_clusters !== nothing
        reordered_clusters = reorder_hclust(given_clusters; order = other_order)
        return (reordered_clusters.order, reordered_clusters)
    elseif clusters === nothing
        return (other_order, nothing)
    else
        return (order, clusters)
    end
end

# The order of all the entries of a side placed without its hidden entries. An order without a tree which isn't
# computed (given, or of the entries as they are) is kept whole, so hiding entries doesn't move the others. Any other
# order is extended to all the entries, with the hidden ones last.
function all_entries_side_order(
    side_data::HeatmapSideData,
    sources::SideSources,
    order::AbstractVector{<:Integer},
    clusters::Maybe{Hclust},
    mask::Union{AbstractVector{Bool}, BitVector},
)::AbstractVector{<:Integer}
    if clusters === nothing
        if sources.order_source == GivenOrder
            given_order = given_entities_order(side_data)
            @assert given_order !== nothing
            return given_order
        elseif sources.order_source == EntryOrder
            return collect(1:length(mask))
        end
    end
    return all_entries_order(order, mask)
end

# The placement of the entries of a graph, clustering all of them. A side with a `reused` placement isn't computed, and
# the other side uses its placement as if it were computed (see `reuse_placement!`).
function compute_clustered_placement(
    graph::HeatmapGraph;
    reused_rows::Maybe{SidePlacement} = nothing,
    reused_columns::Maybe{SidePlacement} = nothing,
)::HeatmapGraphPlacement
    values = arranging_values(graph)
    data_rows_arrange_by = prefer_data(graph.data.rows.arrangement.arrange_by, values)
    data_columns_arrange_by = prefer_data(graph.data.columns.arrangement.arrange_by, values)
    @assert data_rows_arrange_by !== nothing
    @assert data_columns_arrange_by !== nothing

    rows_sources = side_sources(graph.data.rows, graph.configuration.rows)
    columns_sources = side_sources(graph.data.columns, graph.configuration.columns)

    slant_rows = is_slanted_order(rows_sources.order_source)
    slant_columns = is_slanted_order(columns_sources.order_source)

    slant_rows_is_pre_squared = rows_sources.order_source == SlantedPreSquaredOrder
    slant_columns_is_pre_squared = columns_sources.order_source == SlantedPreSquaredOrder

    is_rows_slant_following =
        is_entries_slant_following(graph.data.rows, rows_sources, graph.data.columns, columns_sources)
    is_columns_slant_following =
        is_entries_slant_following(graph.data.columns, columns_sources, graph.data.rows, rows_sources)

    if slant_rows &&
       slant_columns &&
       slant_rows_is_pre_squared == slant_columns_is_pre_squared &&
       data_rows_arrange_by === data_columns_arrange_by
        slant_rows_order, slant_columns_order =
            slanted_orders(data_rows_arrange_by; squared_order = !slant_rows_is_pre_squared)
    else
        slant_rows_order = nothing
        slant_columns_order = nothing

        if slant_rows && reused_rows === nothing
            if columns_sources.order_source == SameOrder
                slant_rows_order, slant_columns_order =
                    slanted_orders(data_rows_arrange_by; same_order = true, squared_order = !slant_rows_is_pre_squared)
            elseif !is_rows_slant_following
                slant_rows_order, _ =
                    slanted_orders(data_rows_arrange_by; order_cols = false, squared_order = !slant_rows_is_pre_squared)
            end
        end

        if slant_columns && reused_columns === nothing
            if rows_sources.order_source == SameOrder
                slant_rows_order, slant_columns_order = slanted_orders(
                    data_columns_arrange_by;
                    same_order = true,
                    squared_order = !slant_columns_is_pre_squared,
                )
            elseif !is_columns_slant_following
                _, slant_columns_order = slanted_orders(
                    data_columns_arrange_by;
                    order_rows = false,
                    squared_order = !slant_columns_is_pre_squared,
                )
            end
        end
    end

    # The rows `arrange_by` is transposed so that, as for the columns, the distances are between its columns.
    data_rows_arrange_by = PermutedDimsArray(data_rows_arrange_by, (2, 1))

    # A side whose slant follows the other side is slanted against the final order of the other side, so it is
    # finalized after it. A side copying from the other one is also finalized after it.
    if is_rows_slant_following
        unordered_rows_hclust = nothing
        if columns_sources.tree_source == SameTree
            unordered_rows_hclust =
                unordered_hclust(graph.data.rows, graph.configuration.rows, rows_sources, data_rows_arrange_by)
        end
        columns_order, columns_hclust = finalize_order(
            graph.data.columns,
            graph.configuration.columns,
            columns_sources,
            data_columns_arrange_by,
            slant_columns_order,
            nothing,
            unordered_rows_hclust,
            reused_columns,
        )
        slant_rows_order, _ =
            slanted_orders(values[:, columns_order]; order_cols = false, squared_order = !slant_rows_is_pre_squared)
        rows_order, rows_hclust = finalize_order(
            graph.data.rows,
            graph.configuration.rows,
            rows_sources,
            data_rows_arrange_by,
            slant_rows_order,
            columns_order,
            columns_hclust,
            reused_rows,
        )
    elseif is_columns_slant_following
        unordered_columns_hclust = nothing
        if rows_sources.tree_source == SameTree
            unordered_columns_hclust = unordered_hclust(
                graph.data.columns,
                graph.configuration.columns,
                columns_sources,
                data_columns_arrange_by,
            )
        end
        rows_order, rows_hclust = finalize_order(
            graph.data.rows,
            graph.configuration.rows,
            rows_sources,
            data_rows_arrange_by,
            slant_rows_order,
            nothing,
            unordered_columns_hclust,
            reused_rows,
        )
        _, slant_columns_order =
            slanted_orders(values[rows_order, :]; order_rows = false, squared_order = !slant_columns_is_pre_squared)
        columns_order, columns_hclust = finalize_order(
            graph.data.columns,
            graph.configuration.columns,
            columns_sources,
            data_columns_arrange_by,
            slant_columns_order,
            rows_order,
            rows_hclust,
            reused_columns,
        )
    elseif same_source(graph.configuration.rows) !== nothing
        columns_order, columns_hclust = finalize_order(
            graph.data.columns,
            graph.configuration.columns,
            columns_sources,
            data_columns_arrange_by,
            slant_columns_order,
            nothing,
            nothing,
            reused_columns,
        )
        rows_order, rows_hclust = finalize_order(
            graph.data.rows,
            graph.configuration.rows,
            rows_sources,
            data_rows_arrange_by,
            slant_rows_order,
            columns_order,
            columns_hclust,
            reused_rows,
        )
    else
        rows_order, rows_hclust = finalize_order(
            graph.data.rows,
            graph.configuration.rows,
            rows_sources,
            data_rows_arrange_by,
            slant_rows_order,
            nothing,
            nothing,
            reused_rows,
        )
        columns_order, columns_hclust = finalize_order(
            graph.data.columns,
            graph.configuration.columns,
            columns_sources,
            data_columns_arrange_by,
            slant_columns_order,
            rows_order,
            rows_hclust,
            reused_columns,
        )
    end

    return HeatmapGraphPlacement(SidePlacement(rows_order, rows_hclust), SidePlacement(columns_order, columns_hclust))
end

"""
    graph_placement(graph::HeatmapGraph)::HeatmapGraphPlacement

Return the [`HeatmapGraphPlacement`](@ref SomeGraphs.SomeGraphsSchema.HeatmapGraphPlacement) of a heatmap `graph`, that
is, the final order of its rows and columns and the trees they were placed by, without rendering it.

The placement is only computed once; showing the graph will reuse it, and vice versa.

Use this to list the entries in the order they are shown:

```julia
ordered_rows_names = graph.data.rows.entities.names[graph_placement(graph).rows.order]
```

Use it to show several graphs in the same order, so they can be compared. Cluster one of them, then give the rest its
order (and, if they use the same groups, they will also have the same gaps):

```julia
graph.configuration.columns.order_source = GruvaeusWainerTreeReorder
other_graph.data.columns.entities.order = graph_placement(graph).columns.order
```

If the graphs also show a dendogram, give them the tree instead of the order. This arranges them in the same order
*and* draws the same tree above each of them (this only makes sense if the graphs share the same columns, as the tree
refers to the original column indices):

```julia
graph.configuration.columns.dendogram_size = 60
other_graph.data.columns.arrangement.hclust = graph_placement(graph).columns.hclust
other_graph.configuration.columns.dendogram_size = 60
```
"""
function graph_placement(graph::HeatmapGraph)::HeatmapGraphPlacement
    final_placement = graph.configuration.final_placement
    if final_placement === nothing
        graph.configuration.final_placement = final_placement = compute_heatmap_placement(graph)
    end
    return final_placement
end

"""
    reset_placement!(graph::HeatmapGraph)::Nothing

Forget the [`HeatmapGraphPlacement`](@ref SomeGraphs.SomeGraphsSchema.HeatmapGraphPlacement) cached for the graph, so
that [`graph_placement`](@ref) (or showing the graph) will compute it again. Call this after changing anything the
placement was computed from.
"""
function reset_placement! end

"""
    reuse_placement!(graph::HeatmapGraph, previous_graph::HeatmapGraph)::Nothing

Reuse the placement cached in the `previous_graph` for each side of the `graph` which would be placed the same way. This
saves clustering or slanting a side again when the graph changed only in other ways (for example, its colors or its
titles).

A side is placed the same way if nothing its placement reads has changed (see the table in
[`HeatmapSideConfiguration`](@ref SomeGraphs.SomeGraphsSchema.HeatmapSideConfiguration)). A side which copies the other
side, or slants with or against it, also needs the other side to be unchanged.

  - If both sides are placed the same way, the `graph` gets the placement of the `previous_graph`.
  - If only one side is, the placement of the `graph` is computed right away, keeping that side's placement.
  - If neither side is, nothing is done, and the placement is computed when it is needed, as usual.

Nothing is done if the `graph` already has its placement, or if the `previous_graph` doesn't have one.

The configuration is compared by value, and the data by identity (`===`). Changing data in place isn't noticed, so give
the `graph` new data instead (as for the cache of [`graph_placement`](@ref)).
"""
function reuse_placement!(graph::HeatmapGraph, previous_graph::HeatmapGraph)::Nothing
    previous_placement = previous_graph.configuration.final_placement
    if graph.configuration.final_placement !== nothing || previous_placement === nothing
        return nothing  # UNTESTED
    end

    reusable = reusable_placement_sides(previous_graph, graph)
    if reusable.is_rows_reusable && reusable.is_columns_reusable
        graph.configuration.final_placement = previous_placement
    elseif reusable.is_rows_reusable || reusable.is_columns_reusable
        graph.configuration.final_placement = compute_heatmap_placement(
            graph;
            reused_rows = reusable.is_rows_reusable ? previous_placement.rows : nothing,
            reused_columns = reusable.is_columns_reusable ? previous_placement.columns : nothing,
        )
    end
    return nothing
end

# What the placement of a side reads (see the table in `HeatmapSideConfiguration`), for deciding whether a placement
# computed before can be reused.
struct SidePlacementInputs
    side_data::HeatmapSideData
    side_configuration::HeatmapSideConfiguration
    sources::SideSources
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}}
    n_entries::Int
    other_side_data::HeatmapSideData
    other_sources::SideSources
    other_mask::Maybe{Union{AbstractVector{Bool}, BitVector}}
    matrix::AbstractMatrix{<:Real}
    log_base::Maybe{LogBase}
    log_regularization::Float32
end

# The placement inputs of the rows and of the columns of a graph.
function sides_placement_inputs(graph::HeatmapGraph)::Tuple{SidePlacementInputs, SidePlacementInputs}
    matrix = entries_values(graph)
    n_rows, n_columns = Core.invokelatest(matrix_size, matrix)::Tuple{Int, Int}
    rows_sources = side_sources(graph.data.rows, graph.configuration.rows)
    columns_sources = side_sources(graph.data.columns, graph.configuration.columns)
    rows_mask, columns_mask = placement_masks(graph)
    scale = graph.configuration.entries.colors.scale
    rows_inputs = SidePlacementInputs(
        graph.data.rows,
        graph.configuration.rows,
        rows_sources,
        rows_mask,
        n_rows,
        graph.data.columns,
        columns_sources,
        columns_mask,
        matrix,
        scale.log_base,
        scale.log_regularization,
    )
    columns_inputs = SidePlacementInputs(
        graph.data.columns,
        graph.configuration.columns,
        columns_sources,
        columns_mask,
        n_columns,
        graph.data.rows,
        rows_sources,
        rows_mask,
        matrix,
        scale.log_base,
        scale.log_regularization,
    )
    return (rows_inputs, columns_inputs)
end

# Whether each side of a heatmap `graph` would be placed exactly as the same side of the `previous_graph`, so the
# placement computed for it can be reused. Configuration is compared by value, and data by identity (`===`), so data
# changed in place isn't noticed.
function reusable_placement_sides(
    previous_graph::HeatmapGraph,
    graph::HeatmapGraph,
)::@NamedTuple{is_rows_reusable::Bool, is_columns_reusable::Bool}
    previous_rows_inputs, previous_columns_inputs = sides_placement_inputs(previous_graph)
    rows_inputs, columns_inputs = sides_placement_inputs(graph)
    is_rows_unchanged = is_side_placement_unchanged(previous_rows_inputs, rows_inputs)
    is_columns_unchanged = is_side_placement_unchanged(previous_columns_inputs, columns_inputs)

    # A side computed from the other side, before or after the change, also needs the other side to be unchanged.
    is_rows_reusable =
        is_rows_unchanged &&
        (is_columns_unchanged || !(is_tied_to_other_side(previous_rows_inputs) || is_tied_to_other_side(rows_inputs)))
    is_columns_reusable =
        is_columns_unchanged && (
            is_rows_unchanged ||
            !(is_tied_to_other_side(previous_columns_inputs) || is_tied_to_other_side(columns_inputs))
        )

    return (; is_rows_reusable, is_columns_reusable)
end

# Whether everything the placement of a side reads is as before, except for the placement of the other side.
function is_side_placement_unchanged(previous_inputs::SidePlacementInputs, inputs::SidePlacementInputs)::Bool
    sources = inputs.sources
    previous_arrangement = previous_inputs.side_data.arrangement
    arrangement = inputs.side_data.arrangement
    # Validation allows the `linkage`, `metric` and `arrange_by` only where they are read.
    if previous_inputs.n_entries != inputs.n_entries ||
       previous_inputs.sources != sources ||
       previous_inputs.mask !== inputs.mask ||
       previous_inputs.side_data.entities.order !== inputs.side_data.entities.order ||
       previous_arrangement.order_by.vector !== arrangement.order_by.vector ||
       previous_arrangement.hclust !== arrangement.hclust ||
       previous_arrangement.arrange_by !== arrangement.arrange_by ||
       previous_inputs.side_configuration.linkage != inputs.side_configuration.linkage ||
       previous_inputs.side_configuration.metric != inputs.side_configuration.metric
        return false
    end

    # Groups may also be given just for their gaps.
    if sources.tree_source == ClusteredTree && (
        previous_arrangement.groups.vector !== arrangement.groups.vector ||
        previous_arrangement.subgroups.vector !== arrangement.subgroups.vector
    )
        return false
    end

    is_slanted = is_slanted_order(sources.order_source)
    is_matrix_read =
        arrangement.arrange_by === nothing &&
        (sources.tree_source == ClusteredTree || sources.tree_source == OrderTree || is_slanted)
    if is_matrix_read && (
        previous_inputs.matrix !== inputs.matrix ||
        previous_inputs.other_mask !== inputs.other_mask ||
        previous_inputs.log_base != inputs.log_base ||
        previous_inputs.log_regularization != inputs.log_regularization
    )
        return false
    end

    # A change of the other side may change how a slanted side is tied to it.
    return !is_slanted || (
        is_slanted_jointly(previous_inputs) == is_slanted_jointly(inputs) &&
        is_slant_following(previous_inputs) == is_slant_following(inputs) &&
        (previous_inputs.other_sources.order_source == SameOrder) == (inputs.other_sources.order_source == SameOrder)
    )
end

# Whether the placement of a side is computed from the other side: it copies its order or tree, slants against its
# final order, or slants together with it.
function is_tied_to_other_side(inputs::SidePlacementInputs)::Bool
    return inputs.sources.order_source == SameOrder ||
           inputs.sources.tree_source == SameTree ||
           is_slant_following(inputs) ||
           is_slanted_jointly(inputs)
end

# Whether a side slants the entries against the final order of the other side.
function is_slant_following(inputs::SidePlacementInputs)::Bool
    return is_entries_slant_following(inputs.side_data, inputs.sources, inputs.other_side_data, inputs.other_sources)
end

# Whether a side slants the entries together with the other side.
function is_slanted_jointly(inputs::SidePlacementInputs)::Bool
    return is_slanted_order(inputs.sources.order_source) &&
           inputs.other_sources.order_source == inputs.sources.order_source &&
           prefer_data(inputs.side_data.arrangement.arrange_by, inputs.matrix) ===
           prefer_data(inputs.other_side_data.arrangement.arrange_by, inputs.matrix)
end

"""
    heatmap_data_size(graph::HeatmapGraph; cell_size::Union{FloatSize, MaybeFloatSize})::MaybePixelSize

The size in pixels of the data area of a heatmap `graph` whose cells are of the `cell_size` (in pixels, possibly less
than one, see [`MaybeFloatSize`](@ref SomeGraphs.SomeGraphsSchema.MaybeFloatSize)). A
[`FloatSize`](@ref SomeGraphs.SomeGraphsSchema.FloatSize), as [`heatmap_cell_size`](@ref) gives, also works. The columns
give the width, and the rows the height. Each is the cell's size times the number of the side's shown entries, plus the
gaps between its groups, rounded up. A `nothing` dimension stays `nothing`.

Set the result as the figure's `data_size` to show the cells at this size. Compute it again whenever the shown entries
or their groups change:

```julia
graph.configuration.figure.data_size =
    heatmap_data_size(graph; cell_size = MaybeFloatSize(; width = 0.5, height = 10.0))
```
"""
function heatmap_data_size(graph::HeatmapGraph; cell_size::GenericSize{<:Maybe{<:Real}})::MaybePixelSize
    n_shown_rows, n_shown_columns = n_shown_entries(graph)
    gap_pixels = data_gap_pixels(graph)
    return MaybePixelSize(;
        width = side_data_pixels(
            ValidationContext(["cell_size", "width"]),
            cell_size.width;
            n_entries = n_shown_columns,
            gap_pixels = gap_pixels.width,
        ),
        height = side_data_pixels(
            ValidationContext(["cell_size", "height"]),
            cell_size.height;
            n_entries = n_shown_rows,
            gap_pixels = gap_pixels.height,
        ),
    )
end

"""
    heatmap_cell_size(graph::HeatmapGraph; data_size::PixelSize)::FloatSize

The size in pixels of the cells of a heatmap `graph` whose data area is of the `data_size`, the reverse of
[`heatmap_data_size`](@ref). It is a [`FloatSize`](@ref SomeGraphs.SomeGraphsSchema.FloatSize), since a cell may be
less than one pixel. The columns give the width, and the rows the height. Each is what the gaps between the
side's groups leave of the data area, divided by the number of the side's shown entries.

For example, the size of the cells of the graph as it is laid out:

```julia
data_rectangle = compile_graph(graph).sizes.data
cell_size = heatmap_cell_size(graph; data_size = PixelSize(data_rectangle.width, data_rectangle.height))
```
"""
function heatmap_cell_size(graph::HeatmapGraph; data_size::PixelSize)::GenericSize{Float32}
    n_shown_rows, n_shown_columns = n_shown_entries(graph)
    gap_pixels = data_gap_pixels(graph)
    validate_is_above(ValidationContext(["data_size", "width"]), data_size.width, gap_pixels.width)
    validate_is_above(ValidationContext(["data_size", "height"]), data_size.height, gap_pixels.height)
    return GenericSize{Float32}(;
        width = (data_size.width - gap_pixels.width) / n_shown_columns,
        height = (data_size.height - gap_pixels.height) / n_shown_rows,
    )
end

# The number of shown rows and shown columns of a heatmap `graph`.
function n_shown_entries(graph::HeatmapGraph)::Tuple{Int, Int}
    matrix = graph.data.entries.matrix
    @assert matrix !== nothing
    rows_mask = graph.data.rows.entities.mask
    columns_mask = graph.data.columns.entities.mask
    n_rows, n_columns = matrix_size(matrix)
    n_shown_rows = rows_mask === nothing ? n_rows : n_shown(rows_mask)
    n_shown_columns = columns_mask === nothing ? n_columns : n_shown(columns_mask)
    return (n_shown_rows, n_shown_columns)
end

# The pixels of the gaps inside the data area of a `graph` along each of its dimensions.
function data_gap_pixels(graph::HeatmapGraph)::PixelSize
    gaps = data_gaps(graph)
    return PixelSize(sum(last, gaps.width; init = 0), sum(last, gaps.height; init = 0))
end

# The pixels of the data area along a side of a heatmap whose `n_entries` shown entries have the `cell_size`, with
# `gap_pixels` of gaps between their groups, or `nothing` if the `cell_size` is `nothing`.
function side_data_pixels(::ValidationContext, ::Nothing; n_entries::Integer, gap_pixels::Integer)::Nothing  # NOLINT
    return nothing
end

function side_data_pixels(context::ValidationContext, cell_size::Real; n_entries::Integer, gap_pixels::Integer)::Int
    validate_is_above(context, cell_size, 0)
    # A cell size computed by `heatmap_cell_size` is a `Float32`, whose rounding error would make `ceil` add a whole
    # pixel to the data size it came from, so the pixels are rounded to a hundredth first.
    return ceil(Int, round(Float64(cell_size) * n_entries + gap_pixels; digits = 2))
end

# The entries of a side which are shown, in the order they are shown in: the order of the data without the hidden
# entries, reversed if the `origin` places the first entry at the far end of the axis.
function displayed_order(
    order::AbstractVector{T},
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}},
    is_reversed::Bool,
)::AbstractVector{<:Integer} where {T <: Integer}
    if mask !== nothing
        order = T[index for index in order if mask[index]]
    end
    return is_reversed ? reverse(order) : order
end

# The final order and tree of a side from its resolved sources: the target order, if the order source names one, then
# the tree, if one is needed, reordered toward the target unless built around it. The `same_order` and `same_hclust`
# are the final order and tree of the other side, for the sources copying from it. The `data_arrange_by` holds the
# entries of the side in its columns. A `reused` placement is returned as is.
function finalize_order(
    side_data::HeatmapSideData,
    side_configuration::HeatmapSideConfiguration,
    sources::SideSources,
    data_arrange_by::AbstractMatrix{<:Real},
    slant_order::Maybe{AbstractVector{<:Integer}},
    same_order::Maybe{AbstractVector{<:Integer}},
    same_hclust::Maybe{Hclust},
    reused::Maybe{SidePlacement},
)::Tuple{AbstractVector{<:Integer}, Maybe{Hclust}}
    if reused !== nothing
        return (reused.order, reused.hclust)
    end

    tree_source = sources.tree_source
    order_source = sources.order_source

    if order_source == GivenOrder
        target_order = given_entities_order(side_data)
    elseif order_source == EntryOrder
        target_order = collect(1:size(data_arrange_by, 2))
    elseif is_slanted_order(order_source)
        target_order = slant_order
    elseif order_source == SameOrder
        target_order = same_order
    else
        @assert is_tree_order(order_source)
        target_order = nothing
    end

    if tree_source === nothing
        @assert target_order !== nothing
        return (target_order, nothing)
    end

    if tree_source == GivenTree
        clusters = side_data.arrangement.hclust
    elseif tree_source == SameTree
        clusters = same_hclust
    elseif tree_source == OrderTree
        @assert target_order !== nothing
        distances, linkage = side_distances(side_configuration, data_arrange_by)
        clusters = ehclust(distances; order = target_order, linkage)
        return (target_order, clusters)
    else
        @assert tree_source == ClusteredTree
        if is_tree_reorder(order_source)
            branchorder = hclust_branchorder(order_source)
        else
            @assert target_order !== nothing
            # Reordering the branches inside `ehclust` keeps its numbered groups and subgroups in the order of their
            # numbers.
            branchorder = target_ranks(side_data, target_order)
        end
        clusters = clustered_hclust(side_data, side_configuration, data_arrange_by, branchorder)
        return (clusters.order, clusters)
    end
    @assert clusters !== nothing

    if target_order !== nothing
        clusters = reorder_hclust(clusters; order = target_order)
    end
    return (clusters.order, clusters)
end

# The rank of each entry in the `target_order` once its entries are stably sorted by their numbered groups and
# subgroups. A merge of a tree ordered by these ranks orders its children by their places among the entries of their
# numbered group and subgroup, so the entries of other ones don't weigh in.
function target_ranks(side_data::HeatmapSideData, target_order::AbstractVector{<:Integer})::Vector{Int}
    groups = side_data.arrangement.groups.vector
    subgroups = side_data.arrangement.subgroups.vector
    group_codes = groups isa AbstractVector{<:Real} ? groups : nothing
    subgroup_codes = subgroups isa AbstractVector{<:Real} ? subgroups : nothing
    entries_order = sort(
        target_order;
        by = entry -> (
            group_codes === nothing ? 0 : group_codes[entry],
            subgroup_codes === nothing ? 0 : subgroup_codes[entry],
        ),
        alg = MergeSort,
    )
    return invperm(entries_order)
end

# The tree of a side before its order is known, for the other side to copy (`SameTree`) when the order of this side
# is a slant which follows the final order of the other side. Validation forbids an `OrderTree` in this case.
function unordered_hclust(
    side_data::HeatmapSideData,
    side_configuration::HeatmapSideConfiguration,
    sources::SideSources,
    data_arrange_by::AbstractMatrix{<:Real},
)::Hclust
    if sources.tree_source == GivenTree
        clusters = side_data.arrangement.hclust
        @assert clusters !== nothing
        return clusters
    end
    @assert sources.tree_source == ClusteredTree
    return clustered_hclust(side_data, side_configuration, data_arrange_by, nothing)
end

# Cluster the entries of a side, constrained by its groups and subgroups, ordering the branches by the `branchorder`.
function clustered_hclust(
    side_data::HeatmapSideData,
    side_configuration::HeatmapSideConfiguration,
    data_arrange_by::AbstractMatrix{<:Real},
    branchorder::Union{Symbol, AbstractVector{<:Integer}, Nothing},
)::Hclust
    distances, linkage = side_distances(side_configuration, data_arrange_by)
    return Core.invokelatest(
        ehclust,
        distances;
        linkage,
        groups = hclust_groups(side_data.arrangement.groups.vector),
        subgroups = hclust_groups(side_data.arrangement.subgroups.vector),
        branchorder,
    )::Hclust{Float32}
end

# The groups (or subgroups) of a side as `ehclust` takes them. Numbered groups which aren't integers become integers in
# the same order.
function hclust_groups(groups::Maybe{AbstractVector})::Maybe{AbstractVector}
    if groups isa AbstractVector{<:Real} && !(groups isa AbstractVector{<:Integer})
        sorted_groups = sort!(unique(groups))
        return Int[searchsortedfirst(sorted_groups, group) for group in groups]
    else
        return groups
    end
end

# The distances between the entries of a side (the columns of the `data_arrange_by`), and the linkage to cluster them
# by.
function side_distances(
    side_configuration::HeatmapSideConfiguration,
    data_arrange_by::AbstractMatrix{<:Real},
)::Tuple{Matrix{Float32}, Symbol}
    configuration_linkage = side_configuration.linkage
    if configuration_linkage === nothing
        configuration_linkage = WardLinkage
    end

    configuration_metric = side_configuration.metric
    if configuration_metric === nothing
        configuration_metric = Euclidean()
    end

    distances = convert(Matrix{Float32}, pairwise(configuration_metric, data_arrange_by; dims = 2))

    fill_undefined_distances!(distances, configuration_metric, data_arrange_by)
    return (distances, hclust_linkage(configuration_linkage))
end

# A metric gives a `NaN` distance between two entries if it can't compare them because one of them is flat: constant
# under `CorrDist`, or all zero under `CosineDist`. Two flat entries are as similar as can be, so their distance is 0. A
# flat entry has no correlation with any other entry, so their distance is 1. Under any other metric, a `NaN` distance
# is 1.
function fill_undefined_distances!(
    distances::Matrix{Float32},
    metric::PreMetric,
    data_arrange_by::AbstractMatrix{<:Real},
)::Nothing
    is_flat_per_entry = flat_entries_mask(metric, data_arrange_by)
    for column_index in axes(distances, 2)
        for row_index in axes(distances, 1)
            if isnan(distances[row_index, column_index])
                is_flat_pair = is_flat_per_entry[row_index] && is_flat_per_entry[column_index]
                distances[row_index, column_index] = is_flat_pair ? 0 : 1
            end
        end
    end
    return nothing
end

# Whether each entry (a column of the `data_arrange_by`) is flat under the `metric` (see `fill_undefined_distances!`).
function flat_entries_mask(metric::PreMetric, data_arrange_by::AbstractMatrix{<:Real})::Vector{Bool}
    if metric isa CorrDist
        return Bool[all(==(first(values)), values) for values in eachcol(data_arrange_by)]
    elseif metric isa CosineDist
        return Bool[all(iszero, values) for values in eachcol(data_arrange_by)]
    else
        return zeros(Bool, size(data_arrange_by, 2))
    end
end

function hclust_linkage(linkage::HeatmapLinkage)::Symbol
    if linkage == SingleLinkage
        return :single
    elseif linkage == AverageLinkage
        return :average
    elseif linkage == CompleteLinkage
        return :complete
    elseif linkage == WardLinkage
        return :ward
    elseif linkage == WardPreSquaredLinkage
        return :ward_presquared
    else
        @assert false
    end
end

function hclust_branchorder(order_source::OrderSource)::Symbol
    if order_source == RCompatibleTreeReorder
        return :r
    elseif order_source == GruvaeusWainerTreeReorder
        return :gruvaeus_wainer
    elseif order_source == BandedAntiRobinsonTreeReorder
        return :banded_anti_robinson
    else
        @assert false
    end
end

# The gap before each shown entry of a side, in pixels (0 for none), in the order they are shown, or `nothing` if the
# side has no gaps. A boundary between the groups is also a boundary between the subgroups, and gets the groups' gap.
function entries_gap_pixels(
    order::AbstractVector{<:Integer},
    groups::Maybe{AbstractVector},
    subgroups::Maybe{AbstractVector},
    side_configuration::HeatmapSideConfiguration,
)::Maybe{Vector{Int32}}
    groups_gap = side_configuration.groups_gap
    subgroups_gap = side_configuration.subgroups_gap

    has_groups_gap = groups !== nothing && groups_gap > 0
    has_subgroups_gap = subgroups !== nothing && subgroups_gap > 0
    if !has_groups_gap && !has_subgroups_gap
        return nothing
    end

    gap_pixels_per_entry = zeros(Int32, length(order))
    prev_group = has_groups_gap ? groups[order[1]] : nothing
    prev_subgroup = has_subgroups_gap ? subgroups[order[1]] : nothing
    for (entry_position, entry_index) in enumerate(order)
        if has_groups_gap && groups[entry_index] != prev_group
            gap_pixels_per_entry[entry_position] = groups_gap
        elseif has_subgroups_gap && subgroups[entry_index] != prev_subgroup
            gap_pixels_per_entry[entry_position] = subgroups_gap
        end
        if has_groups_gap
            prev_group = groups[entry_index]
        end
        if has_subgroups_gap
            prev_subgroup = subgroups[entry_index]
        end
    end

    if all(==(0), gap_pixels_per_entry)
        return nothing
    end
    return gap_pixels_per_entry
end

# The pixels of the gaps between the groups of the shown entries of a heatmap `graph`, along each of its dimensions.
function data_gaps(graph::HeatmapGraph)::PixelsSpent
    # The columns lie along the horizontal axis, and the rows along the vertical one.
    placement = graph_placement(graph)
    return PixelsSpent(
        side_gaps("columns", placement.columns, graph.data.columns, graph.configuration.columns),
        side_gaps("rows", placement.rows, graph.data.rows, graph.configuration.rows),
    )
end

# The pixels of the gaps between the groups of the shown entries of a side, for `data_gaps`.
function side_gaps(
    side_name::AbstractString,
    side_placement::SidePlacement,
    side_data::HeatmapSideData,
    side_configuration::HeatmapSideConfiguration,
)::Vector{Pair{String, Int}}
    gap_pixels_per_entry = entries_gap_pixels(
        displayed_order(side_placement.order, side_data.entities.mask, false),
        side_data.arrangement.groups.vector,
        side_data.arrangement.subgroups.vector,
        side_configuration,
    )
    if gap_pixels_per_entry === nothing
        return Pair{String, Int}[]
    end
    return ["gaps between the $(side_name) groups" => sum(gap_pixels_per_entry)]
end

# The number of rows and columns of a `matrix`. A function barrier for its type.
function matrix_size(matrix::AbstractMatrix)::Tuple{Int, Int}
    return (size(matrix, 1), size(matrix, 2))
end

# The number of entries a `mask` shows. A function barrier for its type.
function n_shown(mask::AbstractVector{Bool})::Int
    return count(mask)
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
    reset_placement!(graph)

    return graph
end

end
