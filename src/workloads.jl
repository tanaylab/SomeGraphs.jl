# Compile the common uses of the graphs when the package is precompiled, so that their first use in a session is fast.
module Workloads

using OrderedCollections
using PrecompileTools

using ..Bars
using ..Common
using ..Distributions
using ..Heatmaps
using ..Scatters
using ..Sources

import ..Common.graph_to_html
import ..Common.graph_to_image
import ..Common.graph_to_json
import ..Common.stop_kaleido
import ..Common.visit_graph_parts
import ..Validations.Maybe

# Convert the `graph` into each format a user shows it in: plain and scripted JSON (an interactive figure), a small and
# a standalone HTML page, and SVG and PNG images. Then read all its fields (see `read_graph_fields`).
function show_graph(graph::Graph)::Nothing
    Core.invokelatest(graph_to_json, graph)
    Core.invokelatest(graph_to_json, graph; kind = ScriptedFigure)
    Core.invokelatest(graph_to_html, graph)
    Core.invokelatest(graph_to_html, graph; standalone = true)
    Core.invokelatest(graph_to_image, graph, "svg")
    Core.invokelatest(graph_to_image, graph, "png")
    read_graph_fields(graph)
    return nothing
end

# Read each field of each part of the `graph` (its data and its configuration) through a dynamic call, as Python reads
# them. Inside this package `getproperty` is always inlined, so without this only its inferred code is cached, and a
# package above this one can't add native code to it. Then a session would compile it again at Python's first read.
function read_graph_fields(graph::Graph)::Nothing
    Core.invokelatest(visit_graph_parts, read_part_fields, graph, Base.IdSet())
    return nothing
end

# Read each field of one `part` of a graph (see `read_graph_fields`).
function read_part_fields(part::Any)::Nothing
    for name in fieldnames(typeof(part))
        Core.invokelatest(getproperty, part, name)
    end
    return nothing
end

# A small heatmap with named rows and columns.
function small_heatmap(names::AbstractVector{<:AbstractString})::HeatmapGraph
    heatmap = Core.invokelatest(
        heatmap_graph;
        entries = Core.invokelatest(MatrixValuesData, Float32[1 2 3; 4 5 6; 7 8 10]),
    )::HeatmapGraph
    Core.invokelatest(put_matrix_names_data!, Core.invokelatest(entries_matrix_fields, heatmap), names, names)
    return heatmap
end

# Build a small graph of each kind, with the data and configuration graphs typically have, and show it in each format
# (see `show_graph`). This runs when the package is precompiled. Each function of this package is called through
# `Core.invokelatest`, since Python calls them dynamically, and a small function called directly is inlined, so its own
# compiled code isn't cached.
function run_workload()::Nothing
    names = ["a", "b", "c"]
    values = Float32[1, 2, 3]

    points = Core.invokelatest(
        points_graph;
        x = Core.invokelatest(VectorValuesData, values),
        y = Core.invokelatest(VectorValuesData, values .* 2),
    )::PointsGraph
    Core.invokelatest(
        put_vector_data!,
        Core.invokelatest(points_colors_vector_fields, points),
        Float32[0.1, 0.5, 0.9];
        title = "colors",
    )
    Core.invokelatest(put_vector_data!, Core.invokelatest(points_sizes_vector_fields, points), values; title = "sizes")
    Core.invokelatest(put_vector_names_data!, Core.invokelatest(points_entities, points), names)
    show_graph(points)

    # A graph given the size of its data area derives its figure's size from it, which lays it out differently. Its
    # first layout differs from later ones, which already know the sizes of an earlier one.
    sized_points = Core.invokelatest(
        points_graph;
        x = Core.invokelatest(VectorValuesData, values),
        y = Core.invokelatest(VectorValuesData, values .* 2),
    )::PointsGraph
    sized_points.configuration.figure.data_size = Core.invokelatest(MaybePixelSize; width = 300, height = 300)
    Core.invokelatest(graph_to_json, sized_points)
    Core.invokelatest(graph_to_json, sized_points)

    # Categorical points with labels and diagonal bands, as a differential expression graph has. The palette has no
    # title, and the axes show percents on a log scale, with the same scale.
    labeled_points = Core.invokelatest(
        points_graph;
        x = Core.invokelatest(VectorValuesData, values ./ 1000),
        y = Core.invokelatest(VectorValuesData, values ./ 500),
    )::PointsGraph
    Core.invokelatest(put_vector_data!, Core.invokelatest(points_colors_vector_fields, labeled_points), ["a", "b", "a"])
    Core.invokelatest(put_vector_names_data!, Core.invokelatest(points_entities, labeled_points), names)
    labeled_points.data.points.label_directions =
        Maybe{LabelDirection}[AwayFromRisingDiagonalDirection, nothing, AwayFromRisingDiagonalDirection]
    configuration = labeled_points.configuration
    configuration.points.colors.palette = OrderedDict("a" => "red", "b" => "blue")
    configuration.points.colors.legend.show = true
    configuration.same_scale = true
    for axis in (configuration.x_axis, configuration.y_axis)
        axis.scale.log_base = Log10Base
        axis.scale.log_regularization = 1e-5
        axis.scale.percent = true
        axis.scale.ticks_digits = 3
        axis.scale.minimum = 0
        axis.scale.maximum = 0.01
    end
    configuration.diagonal_bands.low.offset = 0.125
    configuration.diagonal_bands.low.line.style = DashLine
    configuration.diagonal_bands.middle.offset = 1
    configuration.diagonal_bands.high.offset = 8
    show_graph(labeled_points)

    heatmap = small_heatmap(names)
    heatmap.configuration.rows.order_source = GruvaeusWainerTreeReorder
    heatmap.configuration.columns.order_source = BandedAntiRobinsonTreeReorder
    Core.invokelatest(
        put_vector_data!,
        Core.invokelatest(
            rows_annotations_colors_vector_fields,
            heatmap,
            Core.invokelatest(add_rows_annotation!, heatmap),
        ),
        values;
        title = "rows",
    )
    Core.invokelatest(
        put_vector_data!,
        Core.invokelatest(
            columns_annotations_colors_vector_fields,
            heatmap,
            Core.invokelatest(add_columns_annotation!, heatmap),
        ),
        values;
        title = "columns",
    )

    # An editor changes a copy of a heatmap, which reuses its placement where it can: whole when only the look changes,
    # and the rows' when only the columns are clustered differently.
    restyled_heatmap = Core.invokelatest(clone_sharing_data, heatmap)
    reclustered_heatmap = Core.invokelatest(clone_sharing_data, heatmap)
    show_graph(heatmap)
    restyled_heatmap.configuration.columns.ticks_angle = 45
    reclustered_heatmap.configuration.columns.linkage = AverageLinkage
    for copied_heatmap in (restyled_heatmap, reclustered_heatmap)
        Core.invokelatest(reuse_placement!, copied_heatmap, heatmap)
        show_graph(copied_heatmap)
    end

    # An editor converts between the sizes of a heatmap's data area and of its cells. Python makes the sizes it passes
    # with the constructors, from its own numbers, or none for a dimension which isn't given.
    data_size = Core.invokelatest(PixelSize, heatmap.sizes.data.width, heatmap.sizes.data.height)
    cell_size = Core.invokelatest(heatmap_cell_size, heatmap; data_size)
    Core.invokelatest(heatmap_data_size, heatmap; cell_size)
    for (width, height) in ((2.5, 3.5), (2.5, nothing), (nothing, 3.5))
        maybe_cell_size = Core.invokelatest(GenericSize{Union{Nothing, Float32}}, width, height)
        Core.invokelatest(heatmap_data_size, heatmap; cell_size = maybe_cell_size)
    end

    # A heatmap whose rows are hidden by a computed mask, as a genes heatmap hides the genes without a significant fold.
    masked_heatmap = small_heatmap(names)
    Core.invokelatest(put_vector_mask_data!, Core.invokelatest(rows_entities, masked_heatmap), values .> 1)
    Core.invokelatest(put_vector_data!, Core.invokelatest(columns_entities, masked_heatmap), values; title = "hovers")
    Core.invokelatest(graph_to_json, masked_heatmap)
    Core.invokelatest(graph_to_json, masked_heatmap; kind = ScriptedFigure)

    # Each way of ordering a heatmap's sides calls Slanter differently: clustering by named groups and numbered
    # subgroups or by numbered groups, a clustered tree reordered to a given order, a tree built around a given order, a
    # given tree reordered to a given order, and slanting both sides or only one of them.
    named_groups_heatmap = small_heatmap(names)
    named_groups_heatmap.configuration.columns.order_source = GruvaeusWainerTreeReorder
    named_groups_heatmap.data.columns.arrangement.groups.vector = ["a", "a", "b"]
    named_groups_heatmap.data.columns.arrangement.subgroups.vector = [1, 2, 1]
    numbered_groups_heatmap = small_heatmap(names)
    numbered_groups_heatmap.configuration.columns.order_source = GruvaeusWainerTreeReorder
    numbered_groups_heatmap.data.columns.arrangement.groups.vector = [1, 1, 2]
    clustered_order_heatmap = small_heatmap(names)
    clustered_order_heatmap.configuration.columns.tree_source = ClusteredTree
    clustered_order_heatmap.data.columns.entities.order = [3, 2, 1]
    tree_order_heatmap = small_heatmap(names)
    tree_order_heatmap.configuration.columns.tree_source = OrderTree
    tree_order_heatmap.data.columns.entities.order = [3, 2, 1]
    given_tree_heatmap = small_heatmap(names)
    given_tree_heatmap.data.columns.arrangement.hclust = heatmap.placement.columns.hclust
    given_tree_heatmap.data.columns.entities.order = [3, 2, 1]
    slanted_heatmap = small_heatmap(names)
    slanted_heatmap.configuration.rows.order_source = SlantedOrder
    slanted_heatmap.configuration.columns.order_source = SlantedOrder
    slanted_rows_heatmap = small_heatmap(names)
    slanted_rows_heatmap.configuration.rows.order_source = SlantedPreSquaredOrder
    for ordered_heatmap in (
        named_groups_heatmap,
        numbered_groups_heatmap,
        clustered_order_heatmap,
        tree_order_heatmap,
        given_tree_heatmap,
        slanted_heatmap,
        slanted_rows_heatmap,
    )
        Core.invokelatest(graph_to_json, ordered_heatmap)
    end

    show_graph(Core.invokelatest(bars_graph; values = Core.invokelatest(VectorValuesData, values)))
    show_graph(
        Core.invokelatest(
            series_bars_graph;
            series = [
                Core.invokelatest(SeriesData; values = Core.invokelatest(VectorValuesData, values)),
                Core.invokelatest(SeriesData; values = Core.invokelatest(VectorValuesData, values)),
            ],
        ),
    )

    show_graph(
        Core.invokelatest(
            line_graph;
            x = Core.invokelatest(VectorValuesData, values),
            y = Core.invokelatest(VectorValuesData, values),
        ),
    )
    show_graph(
        Core.invokelatest(
            lines_graph;
            lines = [
                Core.invokelatest(
                    LineData;
                    x = Core.invokelatest(VectorValuesData, values),
                    y = Core.invokelatest(VectorValuesData, values),
                ),
            ],
        ),
    )

    samples = Float32.(collect(1:20))
    show_graph(
        Core.invokelatest(
            distribution_graph;
            distribution = Core.invokelatest(DistributionData; values = Core.invokelatest(VectorValuesData, samples)),
        ),
    )
    show_graph(
        Core.invokelatest(
            distributions_graph;
            distributions = [
                Core.invokelatest(DistributionData; values = Core.invokelatest(VectorValuesData, samples)),
                Core.invokelatest(DistributionData; values = Core.invokelatest(VectorValuesData, samples .* 2)),
            ],
        ),
    )
    Core.invokelatest(stop_kaleido)
    return nothing
end

@compile_workload begin
    run_workload()
end

end  # module
