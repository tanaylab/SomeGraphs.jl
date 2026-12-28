# Compile the common uses of the graphs when the package is precompiled, so that their first use in a session is fast.
# The uses are workload cases, which the compile test also runs, to check that a session compiles none of them.
module Workloads

using OrderedCollections
using PrecompileTools

using ..SomeGraphsSchema

import JSON

import ..Common.Drawing
import ..Common.clone_graph_sharing_data
import ..Common.figure_to_json
import ..Common.show_graph
import ..Common.visit_graph_parts
import ..Heatmaps.graph_placement
import ..Heatmaps.heatmap_cell_size
import ..Heatmaps.heatmap_data_size
import ..Heatmaps.reuse_placement!
import ..Images.compiled_figure
import ..Images.page_message
import ..Validations.Maybe

# A case of the workload: its `name`, the `graph` it uses (a key of `GRAPHS`), and the `call` to make on that graph.
struct WorkloadCase
    name::String
    graph::String
    call::Function
end

# Each builder and each case calls the API through `Core.invokelatest`, since Python calls it dynamically. A small API
# function called directly is inlined into its caller. Then its own compiled code isn't cached, so a user's first call
# compiles it.

# The data of the graphs. Their sizes don't matter, but their types do.
const NAMES = ["a", "b", "c"]
const VALUES = Float32[1, 2, 3]
const SAMPLES = Float32.(collect(1:20))

# Read each field of each part of the `graph` (its data and its configuration) through a dynamic call, as Python reads
# them. Inside this package `getproperty` is always inlined, so without this only its inferred code is cached, and a
# package above this one can't add native code to it. Then a session would compile it again at Python's first read.
Base.@nospecializeinfer function read_graph_fields(@nospecialize(graph::Graph))::Nothing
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

# Points with colors, sizes and names.
function build_points()::PointsGraph
    points = Core.invokelatest(
        points_graph;
        x = Core.invokelatest(VectorTitledData; vector = VALUES),
        y = Core.invokelatest(VectorTitledData; vector = VALUES .* 2),
    )::PointsGraph
    Core.invokelatest(
        put_vector_data!,
        Core.invokelatest(points_colors_vector_fields, points),
        Float32[0.1, 0.5, 0.9];
        title = "colors",
    )
    Core.invokelatest(put_vector_data!, Core.invokelatest(points_sizes_vector_fields, points), VALUES; title = "sizes")
    Core.invokelatest(put_vector_names_data!, Core.invokelatest(points_entities, points), NAMES)
    return points
end

# Points given the size of their data area. Their figure's size is derived from it, which lays them out differently.
function build_sized_points()::PointsGraph
    sized_points = Core.invokelatest(
        points_graph;
        x = Core.invokelatest(VectorTitledData; vector = VALUES),
        y = Core.invokelatest(VectorTitledData; vector = VALUES .* 2),
    )::PointsGraph
    sized_points.configuration.figure.data_size = Core.invokelatest(MaybePixelSize; width = 300, height = 300)
    return sized_points
end

# Categorical points with labels and diagonal bands, as a differential expression graph has. The palette has no title,
# and the axes show percents on a log scale, with the same scale.
function build_labeled_points()::PointsGraph
    labeled_points = Core.invokelatest(
        points_graph;
        x = Core.invokelatest(VectorTitledData; vector = VALUES ./ 1000),
        y = Core.invokelatest(VectorTitledData; vector = VALUES ./ 500),
    )::PointsGraph
    Core.invokelatest(put_vector_data!, Core.invokelatest(points_colors_vector_fields, labeled_points), ["a", "b", "a"])
    Core.invokelatest(put_vector_names_data!, Core.invokelatest(points_entities, labeled_points), NAMES)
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
    return labeled_points
end

# A small heatmap with named rows and columns.
function small_heatmap()::HeatmapGraph
    heatmap = Core.invokelatest(
        heatmap_graph;
        entries = Core.invokelatest(MatrixTitledData; matrix = Float32[1 2 3; 4 5 6; 7 8 10]),
    )::HeatmapGraph
    Core.invokelatest(
        put_matrix_names_data!,
        Core.invokelatest(entries_matrix_fields, heatmap);
        name_per_row = NAMES,
        name_per_column = NAMES,
    )
    return heatmap
end

# A small heatmap whose rows and columns are clustered and reordered, with an annotation on each side.
function build_heatmap()::HeatmapGraph
    heatmap = small_heatmap()
    heatmap.configuration.rows.order_source = GruvaeusWainerTreeReorder
    heatmap.configuration.columns.order_source = BandedAntiRobinsonTreeReorder
    Core.invokelatest(
        put_vector_data!,
        Core.invokelatest(
            rows_annotations_colors_vector_fields,
            heatmap;
            index = Core.invokelatest(add_rows_annotation!, heatmap),
        ),
        VALUES;
        title = "rows",
    )
    Core.invokelatest(
        put_vector_data!,
        Core.invokelatest(
            columns_annotations_colors_vector_fields,
            heatmap;
            index = Core.invokelatest(add_columns_annotation!, heatmap),
        ),
        VALUES;
        title = "columns",
    )
    return heatmap
end

# A copy of the heatmap of `build_heatmap`, changed by an editor (with `edit!`), which reuses the placement of the
# original where it can: whole when only the look changes, and the rows' when only the columns are clustered
# differently.
function build_edited_heatmap(edit!::Function)::HeatmapGraph
    heatmap = build_heatmap()
    edited_heatmap = Core.invokelatest(clone_graph_sharing_data, heatmap)
    Core.invokelatest(graph_placement, heatmap)
    edit!(edited_heatmap.configuration)
    Core.invokelatest(reuse_placement!, edited_heatmap, heatmap)
    return edited_heatmap
end

# An editor converts between the sizes of the data area of the `heatmap` and of its cells. Python makes the sizes it
# passes with the constructors, from its own numbers, or none for a dimension which isn't given.
function convert_heatmap_sizes(heatmap::HeatmapGraph)::Nothing
    data_size = Core.invokelatest(PixelSize, 300, 200)
    cell_size = Core.invokelatest(heatmap_cell_size, heatmap; data_size)
    Core.invokelatest(heatmap_data_size, heatmap; cell_size)
    for (width, height) in ((2.5, 3.5), (2.5, nothing), (nothing, 3.5))
        maybe_cell_size = Core.invokelatest(MaybeFloatSize, width, height)
        Core.invokelatest(heatmap_data_size, heatmap; cell_size = maybe_cell_size)
    end
    return nothing
end

# A heatmap whose rows are hidden by a computed mask, as a genes heatmap hides the genes without a significant fold. Its
# palette is given by name, as a genes heatmap's is.
function build_masked_heatmap()::HeatmapGraph
    masked_heatmap = small_heatmap()
    masked_heatmap.configuration.entries.colors.palette = "Viridis"
    Core.invokelatest(put_vector_mask_data!, Core.invokelatest(rows_entities, masked_heatmap), VALUES .> 1)
    Core.invokelatest(put_vector_data!, Core.invokelatest(columns_entities, masked_heatmap), VALUES; title = "hovers")
    return masked_heatmap
end

# Each way of ordering a heatmap's sides calls Slanter differently, so each has a heatmap of its own below.

# A heatmap whose columns are clustered by named groups and numbered subgroups, and labelled by the subgroups.
function build_named_groups_heatmap()::HeatmapGraph
    named_groups_heatmap = small_heatmap()
    named_groups_heatmap.configuration.columns.order_source = GruvaeusWainerTreeReorder
    named_groups_heatmap.configuration.columns.ticks_source = SubgroupsTicks
    named_groups_heatmap.data.columns.arrangement.groups.vector = ["a", "a", "b"]
    named_groups_heatmap.data.columns.arrangement.subgroups.vector = [1, 2, 1]
    return named_groups_heatmap
end

# A heatmap whose columns are clustered by numbered groups, and labelled by the groups.
function build_numbered_groups_heatmap()::HeatmapGraph
    numbered_groups_heatmap = small_heatmap()
    numbered_groups_heatmap.configuration.columns.order_source = GruvaeusWainerTreeReorder
    numbered_groups_heatmap.configuration.columns.ticks_source = GroupsTicks
    numbered_groups_heatmap.data.columns.arrangement.groups.vector = [1, 1, 2]
    return numbered_groups_heatmap
end

# A heatmap whose columns' clustered tree is reordered to a given order.
function build_clustered_order_heatmap()::HeatmapGraph
    clustered_order_heatmap = small_heatmap()
    clustered_order_heatmap.configuration.columns.tree_source = ClusteredTree
    clustered_order_heatmap.data.columns.entities.order = [3, 2, 1]
    return clustered_order_heatmap
end

# A heatmap whose columns' tree is built around a given order.
function build_tree_order_heatmap()::HeatmapGraph
    tree_order_heatmap = small_heatmap()
    tree_order_heatmap.configuration.columns.tree_source = OrderTree
    tree_order_heatmap.data.columns.entities.order = [3, 2, 1]
    return tree_order_heatmap
end

# A heatmap whose columns' given tree is reordered to a given order. The tree is the columns' tree of the placement of
# the heatmap of `build_heatmap`.
function build_given_tree_heatmap()::HeatmapGraph
    heatmap = build_heatmap()
    given_tree_heatmap = small_heatmap()
    given_tree_heatmap.data.columns.arrangement.hclust = Core.invokelatest(graph_placement, heatmap).columns.hclust
    given_tree_heatmap.data.columns.entities.order = [3, 2, 1]
    return given_tree_heatmap
end

# A heatmap whose rows and columns are both slanted.
function build_slanted_heatmap()::HeatmapGraph
    slanted_heatmap = small_heatmap()
    slanted_heatmap.configuration.rows.order_source = SlantedOrder
    slanted_heatmap.configuration.columns.order_source = SlantedOrder
    return slanted_heatmap
end

# A heatmap whose rows only are slanted, pre-squared.
function build_slanted_rows_heatmap()::HeatmapGraph
    slanted_rows_heatmap = small_heatmap()
    slanted_rows_heatmap.configuration.rows.order_source = SlantedPreSquaredOrder
    return slanted_rows_heatmap
end

# Bars of two series.
function build_series_bars()::SeriesBarsGraph
    return Core.invokelatest(
        series_bars_graph;
        series = [
            Core.invokelatest(SeriesData; values = Core.invokelatest(VectorTitledData; vector = VALUES)),
            Core.invokelatest(SeriesData; values = Core.invokelatest(VectorTitledData; vector = VALUES)),
        ],
    )
end

# Lines with a single line.
function build_lines()::LinesGraph
    return Core.invokelatest(
        lines_graph;
        lines = [
            Core.invokelatest(
                LineData;
                x = Core.invokelatest(VectorTitledData; vector = VALUES),
                y = Core.invokelatest(VectorTitledData; vector = VALUES),
            ),
        ],
    )
end

# Two distributions.
function build_distributions()::DistributionsGraph
    return Core.invokelatest(
        distributions_graph;
        distributions = [
            Core.invokelatest(DistributionData; values = Core.invokelatest(VectorTitledData; vector = SAMPLES)),
            Core.invokelatest(DistributionData; values = Core.invokelatest(VectorTitledData; vector = SAMPLES .* 2)),
        ],
    )
end

# The graphs, by name, each with how to build it, with the data and configuration graphs typically have.
const GRAPHS = Dict{String, Function}(
    "points" => build_points,
    "sized_points" => build_sized_points,
    "labeled_points" => build_labeled_points,
    "heatmap" => build_heatmap,
    "restyled_heatmap" =>
        () -> build_edited_heatmap(configuration -> (configuration.columns.ticks_angle = 45; return nothing)),
    "reclustered_heatmap" =>
        () ->
            build_edited_heatmap(configuration -> (configuration.columns.linkage = AverageLinkage; return nothing)),
    "masked_heatmap" => build_masked_heatmap,
    "named_groups_heatmap" => build_named_groups_heatmap,
    "numbered_groups_heatmap" => build_numbered_groups_heatmap,
    "clustered_order_heatmap" => build_clustered_order_heatmap,
    "tree_order_heatmap" => build_tree_order_heatmap,
    "given_tree_heatmap" => build_given_tree_heatmap,
    "slanted_heatmap" => build_slanted_heatmap,
    "slanted_rows_heatmap" => build_slanted_rows_heatmap,
    "bars" => () -> Core.invokelatest(bars_graph; values = Core.invokelatest(VectorTitledData; vector = VALUES)),
    "series_bars" => build_series_bars,
    "line" =>
        () -> Core.invokelatest(
            line_graph;
            x = Core.invokelatest(VectorTitledData; vector = VALUES),
            y = Core.invokelatest(VectorTitledData; vector = VALUES),
        ),
    "lines" => build_lines,
    "distribution" =>
        () -> Core.invokelatest(
            distribution_graph;
            distribution = Core.invokelatest(
                DistributionData;
                values = Core.invokelatest(VectorTitledData; vector = SAMPLES),
            ),
        ),
    "distributions" => build_distributions,
)

# The page message of a `graph`, which a compile sends to the export page. Compiling it is Chrome's work, so the
# workload doesn't start Chrome.
Base.@nospecializeinfer function wire_message(@nospecialize(graph::Graph))::String
    return Core.invokelatest(page_message, graph)::String
end

# The path of a reply of the export page's `compile` of a small heatmap, whose matrix is a typed array.
const HEATMAP_COMPILE_REPLY_PATH = joinpath(@__DIR__, "assets", "heatmap_compile_reply.json")
include_dependency(HEATMAP_COMPILE_REPLY_PATH)

# The JSON of the figure of the stored compile reply of a heatmap, as `compile_graph` reads a reply. The `heatmap`
# itself isn't used, since the reply is stored.
Base.@nospecializeinfer function stored_figure_json(@nospecialize(heatmap::Graph))::String  # NOLINT
    reply = JSON.parse(read(HEATMAP_COMPILE_REPLY_PATH, String))
    return Core.invokelatest(figure_to_json, Core.invokelatest(compiled_figure, reply, "HeatmapGraph"))::String
end

# The `format` of a shown `graph`, which saves no file.
Base.@nospecializeinfer function shown_drawing(@nospecialize(graph::Graph), format::DrawingFormat)::Drawing
    return Core.invokelatest(show_graph, graph; format, directory = nothing)::Drawing
end

# The formats a user shows a graph in, by name: the page message which compiles it or draws its image, a small and a
# standalone HTML page, and its fields as Python reads them (see `read_graph_fields`).
const FORMATS = Pair{String, Function}[
    "wire" => wire_message,
    "html" => graph -> shown_drawing(graph, HtmlFormat),
    "standalone_html" => graph -> shown_drawing(graph, StandaloneHtmlFormat),
    "fields" => read_graph_fields,
]

# The formats of a graph whose parts are of the same types as those of another graph's, so its fields add nothing.
const FORMATS_BUT_FIELDS = ["wire", "html", "standalone_html"]

# The cases which show the graph named `graph_name` in each of the formats named `format_names` (by default, all).
function shown_cases(  # NOT COMPILED
    graph_name::AbstractString,
    format_names::AbstractVector{<:AbstractString} = first.(FORMATS),
)::Vector{WorkloadCase}
    call_per_format_name = Dict(FORMATS)
    return WorkloadCase[
        WorkloadCase("$(graph_name).$(format_name)", graph_name, call_per_format_name[format_name]) for
        format_name in format_names
    ]
end

# The cases the workload covers, in the order they run. To cover a new case (e.g. one a user's compile report shows),
# add a graph to `GRAPHS` and its cases here.
const WORKLOAD_CASES = vcat(
    shown_cases("points"),
    shown_cases("sized_points", ["wire"]),
    shown_cases("labeled_points", FORMATS_BUT_FIELDS),
    # A heatmap's page holds its placement, which the export page computes, so the workload writes no heatmap's page.
    shown_cases("heatmap", ["wire", "fields"]),
    [WorkloadCase("heatmap.figure", "heatmap", stored_figure_json)],
    [WorkloadCase("heatmap.cell_sizes", "heatmap", convert_heatmap_sizes)],
    shown_cases("restyled_heatmap", ["wire"]),
    shown_cases("reclustered_heatmap", ["wire"]),
    shown_cases("masked_heatmap", ["wire"]),
    shown_cases("named_groups_heatmap", ["wire"]),
    shown_cases("numbered_groups_heatmap", ["wire"]),
    shown_cases("clustered_order_heatmap", ["wire"]),
    shown_cases("tree_order_heatmap", ["wire"]),
    shown_cases("given_tree_heatmap", ["wire"]),
    shown_cases("slanted_heatmap", ["wire"]),
    shown_cases("slanted_rows_heatmap", ["wire"]),
    shown_cases("bars"),
    shown_cases("series_bars"),
    shown_cases("line"),
    shown_cases("lines"),
    shown_cases("distribution"),
    shown_cases("distributions"),
)

# The builders, which a caller may call with no arguments, and put the data into the graph afterwards.
const BUILDERS = Function[
    points_graph,
    line_graph,
    lines_graph,
    bars_graph,
    series_bars_graph,
    distribution_graph,
    distributions_graph,
    heatmap_graph,
]

# Run every workload case, each on its graph, which is built when its first case runs, then call every builder with no
# arguments. This runs when the package is precompiled.
function run_workload()::Nothing
    graph_per_name = Dict{String, Graph}()
    for workload_case in WORKLOAD_CASES
        graph = get(graph_per_name, workload_case.graph, nothing)
        if graph === nothing
            # A builder called directly may be inlined into its caller, and then its own compiled code isn't cached.
            graph = Core.invokelatest(GRAPHS[workload_case.graph])::Graph
            graph_per_name[workload_case.graph] = graph
        end
        workload_case.call(graph)
    end
    for builder in BUILDERS
        Core.invokelatest(builder)
    end
    return nothing
end

@compile_workload begin
    run_workload()
end

end  # module
