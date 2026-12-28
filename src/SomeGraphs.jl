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
    save_drawing,
    show_drawing

include("export_driver.jl")

include("distributions.jl")

include("scatters.jl")

include("bars.jl")

include("heatmaps.jl")

include("sources.jl")
@reexport using .Sources: matrix_sink_error, vector_sink_error

include("schema_converter.jl")

include("images.jl")

include("pages.jl")

include("workloads.jl")

end  # module
