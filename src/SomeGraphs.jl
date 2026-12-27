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
@reexport using .NumberTexts

include("templates.jl")
@reexport using .Templates

# The modules below export their names to each other. Only their names which the schema doesn't have are reexported.

include("common.jl")
@reexport using .Common:
    CategoricalColors,
    categorical_palette,
    clone_graph_sharing_data,
    compile_graph,
    ContinuousColors,
    default_draw_seconds_per_entry,
    default_figure_directory,
    default_figure_format,
    Drawing,
    Drawings,
    EMPTY_CATEGORY_COLOR,
    FigureKind,
    figure_to_json,
    flip_graph_axes,
    flip_graph_axes!,
    GenericRange,
    GraphFigure,
    graph_to_figure,
    graph_to_html,
    graph_to_image,
    graph_to_json,
    graph_to_wire,
    is_relevant_field,
    is_specified_field,
    log_hover_format,
    MaybeRange,
    number_format,
    percent_format,
    PlainFigure,
    PlotlyFigure,
    Range,
    render_graph,
    save_graph,
    scientific_format,
    ScriptedFigure,
    set_figure_defaults,
    show_graph,
    SOME_GRAPHS_SCRIPT,
    StaticFigure,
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
