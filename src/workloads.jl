# Compile the common uses of the graphs when the package is precompiled, so that their first use in a session is fast.
module Workloads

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

# Convert the `graph` into each format a user shows it in: plain and scripted JSON (an interactive figure), a small and
# a standalone HTML page, and SVG and PNG images.
function show_graph(graph::Graph)::Nothing
    graph_to_json(graph)
    graph_to_json(graph; kind = ScriptedFigure)
    graph_to_html(graph)
    graph_to_html(graph; standalone = true)
    graph_to_image(graph, "svg")
    graph_to_image(graph, "png")
    return nothing
end

# Build a small graph of each kind, with the data and configuration graphs typically have, and show it in each format
# (see `show_graph`). This runs when the package is precompiled.
function run_workload()::Nothing
    names = ["a", "b", "c"]
    values = Float32[1, 2, 3]

    points = points_graph(; x = VectorValuesData(values), y = VectorValuesData(values .* 2))
    put_vector_data!(points_colors_vector_fields(points), Float32[0.1, 0.5, 0.9]; title = "colors")
    put_vector_data!(points_sizes_vector_fields(points), values; title = "sizes")
    put_vector_names_data!(points_entities(points), names)
    show_graph(points)

    heatmap = heatmap_graph(; entries = MatrixValuesData(Float32[1 2 3; 4 5 6; 7 8 10]))
    heatmap.configuration.rows.order_source = OptimalTreeReorder
    heatmap.configuration.columns.order_source = OptimalTreeReorder
    put_matrix_names_data!(entries_matrix_fields(heatmap), names, names)
    put_vector_data!(
        rows_annotations_colors_vector_fields(heatmap, add_rows_annotation!(heatmap)),
        values;
        title = "rows",
    )
    put_vector_data!(
        columns_annotations_colors_vector_fields(heatmap, add_columns_annotation!(heatmap)),
        values;
        title = "columns",
    )
    show_graph(heatmap)

    show_graph(bars_graph(; values = VectorValuesData(values)))
    show_graph(
        series_bars_graph(;
            series = [SeriesData(; values = VectorValuesData(values)), SeriesData(; values = VectorValuesData(values))],
        ),
    )

    show_graph(line_graph(; x = VectorValuesData(values), y = VectorValuesData(values)))
    show_graph(lines_graph(; lines = [LineData(; x = VectorValuesData(values), y = VectorValuesData(values))]))

    samples = Float32.(collect(1:20))
    show_graph(distribution_graph(; distribution = DistributionData(; values = VectorValuesData(samples))))
    show_graph(
        distributions_graph(;
            distributions = [
                DistributionData(; values = VectorValuesData(samples)),
                DistributionData(; values = VectorValuesData(samples .* 2)),
            ],
        ),
    )
    stop_kaleido()
    return nothing
end

@compile_workload begin
    run_workload()
end

end  # module
