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
    COLOR_SCALES_LOCK,
    compile_graph,
    ContinuousColors,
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
    GenericSize,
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
    NAMED_COLOR_SCALES,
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
@reexport using .Distributions: distribution_graph, distributions_graph

include("scatters.jl")
@reexport using .Scatters: line_graph, lines_graph, points_density, points_graph

include("bars.jl")
@reexport using .Bars: bars_graph, series_bars_graph

include("heatmaps.jl")
@reexport using .Heatmaps:
    graph_placement, heatmap_cell_size, heatmap_data_size, heatmap_graph, reset_placement!, reuse_placement!

include("sources.jl")
@reexport using .Sources:
    add_hovers!,
    AnyContainer,
    AnyLeaf,
    AnySink,
    ConfigurationContainer,
    ConfigurationLeaf,
    ConfigurationSink,
    DataContainer,
    DataLeaf,
    DataSink,
    fill_annotations!,
    fill_arrangement!,
    fill_configuration!,
    fill_entities!,
    fill_placement!,
    fill_side!,
    get_matrix_names_data,
    get_vector_names_data,
    MatrixDataLeaf,
    MatrixDataSinks,
    matrix_sink_error,
    put_matrix_data!,
    put_matrix_names_data!,
    put_vector_data!,
    put_vector_mask_data!,
    put_vector_names_data!,
    put_vector_order_data!,
    put_vector_tree_data!,
    Sinks,
    VectorDataLeaf,
    VectorDataSinks,
    vector_sink_error,
    visit_configuration_sinks,
    visit_data_sinks,
    visit_graph_parts

include("schema_converter.jl")

include("images.jl")

include("pages.jl")

include("workloads.jl")

end  # module
