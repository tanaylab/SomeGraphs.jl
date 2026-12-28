"""
Wrappers around Plotly to generate some kinds of graphs.

The included modules are:

![](assets/modules.svg)
"""
module SomeGraphs

using Reexport

include("validations.jl")

include(joinpath("..", "vendored", "SomeGraphsSchema.jl"))
@reexport using .SomeGraphsSchema

include("number_texts.jl")

include("templates.jl")
@reexport using .Templates

# The modules below export their names to each other. Only their names which the schema doesn't have are reexported.

include("common.jl")
@reexport using .Common:
    CategoricalColors,
    clone_graph_sharing_data,
    compile_graph,
    ContinuousColors,
    Drawing,
    Drawings,
    EMPTY_CATEGORY_COLOR,
    figure_to_json,
    flip_graph_axes,
    flip_graph_axes!,
    GenericRange,
    GraphFigure,
    graph_to_wire,
    MaybeRange,
    PlotlyFigure,
    Range,
    render_graph,
    save_drawing,
    save_graph,
    show_drawing,
    show_graph,
    validate_graph

include("utilities.jl")

include("export_driver.jl")

include("distributions.jl")

include("scatters.jl")

include("bars.jl")

include("heatmaps.jl")
@reexport using .Heatmaps: graph_placement, heatmap_cell_size, heatmap_data_size, reset_placement!, reuse_placement!

include("sources.jl")
@reexport using .Sources: add_hovers!, matrix_sink_error, vector_sink_error

include("schema_converter.jl")

include("images.jl")

include("pages.jl")

include("workloads.jl")

end  # module
