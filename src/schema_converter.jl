"""
Convert a graph to the structs of the SomeGraphs schema, which SomeGraphs.js renders, and back. `SomeGraphs` doesn't
re-export this.

Each struct of SomeGraphs.jl becomes the schema's struct of the same name, field by field. The schema's constructors
convert the shorthands which SomeGraphs.jl holds (e.g. a palette given as a string, or a hover line given as a vector
of strings). The values which the schema has no shorthand for are converted here: a hover format, a metric, a palette
given as a `Dict`, and the vectors of tuples of the edges and of the polygon of a points graph.

Back from the schema, each struct becomes SomeGraphs.jl's struct of the same name. A palette, a metric, a hover format,
a hover line of texts, and an edge, a point or a box become the values which SomeGraphs.jl holds for them.
"""
module SchemaConverter

export schema_graph
export some_graphs_graph

import Distances
import OrderedCollections.OrderedDict

using ..Bars
using ..Common
using ..Distributions
using ..Heatmaps
using ..Scatters
using ..Validations

import ..Common.DEFAULT_SOME_GRAPHS_HOVER_FORMAT
import ..Common.julia_categorical_palette
import ..Common.some_graphs_hover_format
import ..SomeGraphsSchema
import ..Validations.Maybe

# The structs and enums of SomeGraphs.jl, by their names. The root module exports the schema's types of these names.
const SOME_GRAPHS_BINDINGS = Dict{Symbol, Any}(
    name => getfield(some_graphs_module, name) for
    some_graphs_module in (Common, Distributions, Scatters, Bars, Heatmaps) for name in names(some_graphs_module)
)

# The fields of SomeGraphs.jl's structs which the schema doesn't have (the results of drawing), as the names of the
# struct and the field.
const SKIPPED_FIELDS =
    Set{Tuple{Symbol, Symbol}}([(:FigureConfiguration, :final_sizes), (:HeatmapGraphConfiguration, :final_placement)])

# The fields of the schema's structs which SomeGraphs.jl's structs don't have, as the names of the struct and the
# field. A converted struct gives them their defaults.
const DEFAULTED_FIELDS = Set{Tuple{Symbol, Symbol}}([
    (:FigureConfiguration, :font_family),
    (:FigureConfiguration, :fonts),
    (:ColorsConfiguration, :by_density),
])

# The metrics of SomeGraphs.jl which the schema has, with their schema values.
const SCHEMA_METRICS = (
    (Distances.Euclidean(), SomeGraphsSchema.EuclideanMetric),
    (Distances.CorrDist(), SomeGraphsSchema.CorrelationMetric),
    (Distances.CosineDist(), SomeGraphsSchema.CosineMetric),
    (Distances.Cityblock(), SomeGraphsSchema.ManhattanMetric),
)

# The fields of SomeGraphs.jl's structs whose vectors of tuples are vectors of the schema's structs, as the names of the
# struct and the field, with the schema's struct.
const TUPLE_ELEMENT_TYPES =
    Dict((:EdgesData, :points) => SomeGraphsSchema.Edge, (:SelectionData, :polygon) => SomeGraphsSchema.Point)

# The element types of arrays whose values the schema takes as they are.
const PLAIN_ELEMENT = Union{Real, AbstractString, Nothing, Tuple}

# The end of the JavaScript of a `number_format` or a `percent_format`: the kind, `digits`, `sigdigits` and `separated`.
const NUMBER_TEXT_REGEX =
    r"\nreturn \(value\) => (number|percent)_text\(value, (null|\d+), (null|\d+), (true|false)\);\n\}\)\(\)$"

# The end of the JavaScript of a `scientific_format`: `digits` and `separated`.
const SCIENTIFIC_TEXT_REGEX = r"\nreturn \(value\) => scientific_text\(value, (\d+), (true|false)\);\n\}\)\(\)$"

# The JavaScript of a `log_hover_format`: the JavaScript of its format, the scale (100 for a percent), and the base.
const LOG_TEXT_REGEX =
    r"\nconst format = (.*);\nreturn \(value\) => \{\n.*Math\.log\((1|100) \* value\) / Math\.log\((2|10)\)"s

"""
    schema_graph(graph::Graph)::SomeGraphsSchema.Graph

The schema's graph of a `graph`, of the type named after its data (e.g. `PointsGraph` for a `PointsGraphData`).
"""
Base.@nospecializeinfer function schema_graph(@nospecialize(graph::Graph))::SomeGraphsSchema.Graph
    type_name = Symbol(Common.graph_kind_name(graph))
    # `schema_struct` specializes on the graph, so the workload compiles the constructor of each schema struct.
    converted_graph = Core.invokelatest(schema_struct, graph)::SomeGraphsSchema.Graph  # NOFLOSS
    @assert typeof(converted_graph) === getfield(SomeGraphsSchema, type_name)
    return converted_graph
end

# A graph of the schema is its own schema's graph.
Base.@nospecializeinfer function schema_graph(@nospecialize(graph::SomeGraphsSchema.Graph))::SomeGraphsSchema.Graph
    return graph
end

Base.@nospecializeinfer function Common.graph_to_wire(
    @nospecialize(graph::Common.AnyGraph),
)::Tuple{String, Vector{Vector{UInt8}}}
    return SomeGraphsSchema.to_wire(schema_graph(graph); name = "graph")
end

# The value of the schema for a value of SomeGraphs.jl: a struct or an enum of the same name, an array of converted
# elements, or the value itself, for the schema's constructors to take.
function schema_value(value::Any)::Any
    if is_some_graphs_type(typeof(value))
        return schema_struct(value)
    else
        return value
    end
end

function schema_value(value::Enum)::Enum
    @assert is_some_graphs_type(typeof(value))
    schema_enum = getfield(SomeGraphsSchema, Symbol(value))
    @assert nameof(typeof(schema_enum)) == nameof(typeof(value))
    return schema_enum
end

# An empty array gets the schema's element type, which `map` can't tell.
function schema_value(values::AbstractArray)::AbstractArray
    element_type = eltype(values)
    if element_type <: PLAIN_ELEMENT
        return values
    elseif isempty(values) && element_type isa DataType && is_some_graphs_type(element_type)
        return similar(values, schema_type_of(element_type))
    else
        return map(schema_value, values)
    end
end

# A categorical palette, as `CategoricalColors` gives it, in the dictionary's order.
function schema_value(palette::AbstractDict)::SomeGraphsSchema.CategoricalPalette
    return SomeGraphsSchema.CategoricalPalette(; categories = collect(keys(palette)), colors = collect(values(palette)))
end

function schema_value(metric::Distances.PreMetric)::SomeGraphsSchema.HeatmapMetric
    for (some_graphs_metric, schema_metric) in SCHEMA_METRICS
        if metric == some_graphs_metric
            return schema_metric
        end
    end
    return error("a metric which the schema doesn't have: $(metric)")
end

# A hover format, from the parameters in its JavaScript. The default format is no format in the schema. Making the same
# format from these parameters must give the same JavaScript and Plotly template.
function schema_value(hover_format::HoverFormat)::Maybe{SomeGraphsSchema.HoverFormat}
    if hover_format === DEFAULT_SOME_GRAPHS_HOVER_FORMAT
        return nothing
    end
    schema_format = schema_hover_format(hover_format.javascript)
    remade_format = some_graphs_hover_format(schema_format)
    if remade_format.javascript != hover_format.javascript || remade_format.plotly != hover_format.plotly
        error("a hover format which the schema doesn't have:\n$(hover_format.javascript)")
    end
    return schema_format
end

# The schema's struct of the same name, with the converted values of the fields of the same names. The schema's fields
# which SomeGraphs.jl's struct doesn't have get their defaults.
function schema_struct(value::Any)::Any
    type = typeof(value)
    schema_type = schema_type_of(type)
    field_names = Symbol[name for name in fieldnames(type) if !((nameof(type), name) in SKIPPED_FIELDS)]
    schema_field_names = collect(fieldnames(schema_type))
    converted_names = Symbol[name for name in schema_field_names if !((nameof(schema_type), name) in DEFAULTED_FIELDS)]
    @assert sort(field_names) == sort(converted_names)
    if length(converted_names) == length(schema_field_names)
        return schema_type(
            (schema_field_value(nameof(type), name, getfield(value, name)) for name in schema_field_names)...,
        )
    else
        return schema_type(;
            (name => schema_field_value(nameof(type), name, getfield(value, name)) for name in converted_names)...,
        )
    end
end

# The value of the schema for the value of a field of a struct of SomeGraphs.jl.
function schema_field_value(type_name::Symbol, field_name::Symbol, value::Any)::Any
    element_type = get(TUPLE_ELEMENT_TYPES, (type_name, field_name), nothing)
    if element_type === nothing || value === nothing
        return schema_value(value)
    else
        return collect(element_type, value)
    end
end

# The schema's type of the same name as a type of SomeGraphs.jl. The pixel sizes are aliases of the same struct in
# SomeGraphs.jl, and two structs in the schema.
function schema_type_of(type::Type)::Type
    if type === PixelSize
        return SomeGraphsSchema.PixelSize
    elseif type === MaybePixelSize
        return SomeGraphsSchema.MaybePixelSize
    else
        return getfield(SomeGraphsSchema, nameof(type))
    end
end

# Whether a type is defined by SomeGraphs.jl (or one of its modules), and not by the schema.
function is_some_graphs_type(type::Type)::Bool
    type_module = parentmodule(type)
    while type_module !== SomeGraphsSchema && parentmodule(type_module) !== type_module
        type_module = parentmodule(type_module)
    end
    return type_module === Base.moduleroot(@__MODULE__)
end

# The schema's hover format of the JavaScript of a hover format of SomeGraphs.jl.
function schema_hover_format(javascript::AbstractString)::SomeGraphsSchema.HoverFormat
    number_match = match(NUMBER_TEXT_REGEX, javascript)
    if number_match !== nothing
        kind, digits, sigdigits, separated = captured_texts(number_match)
        format_type = kind == "number" ? SomeGraphsSchema.NumberFormat : SomeGraphsSchema.PercentFormat
        return format_type(;
            digits = optional_integer(digits),
            sigdigits = optional_integer(sigdigits),
            separated = separated == "true",
        )
    end
    scientific_match = match(SCIENTIFIC_TEXT_REGEX, javascript)
    if scientific_match !== nothing
        digits, separated = captured_texts(scientific_match)
        return SomeGraphsSchema.ScientificFormat(; digits = parse(Int, digits), separated = separated == "true")
    end
    log_match = match(LOG_TEXT_REGEX, javascript)
    if log_match !== nothing
        format_javascript, scale, base = captured_texts(log_match)
        return SomeGraphsSchema.LogFormat(;
            format = schema_hover_format(format_javascript)::SomeGraphsSchema.BaseHoverFormat,
            log_base = base == "2" ? SomeGraphsSchema.Log2Base : SomeGraphsSchema.Log10Base,
            percent = scale == "100",
        )
    end
    return error("the JavaScript of a hover format is of no known format:\n$(javascript)")
end

# The texts which a `regex_match` captured. Every group of the regexes here is mandatory, so none is `nothing`.
function captured_texts(regex_match::RegexMatch)::Vector{String}
    return String[capture::AbstractString for capture in regex_match.captures]
end

# An integer in a JavaScript literal, or `nothing` for `null`.
function optional_integer(literal::AbstractString)::Maybe{Int}
    if literal == "null"
        return nothing
    else
        return parse(Int, literal)
    end
end

"""
    some_graphs_graph(graph::SomeGraphsSchema.Graph)::Graph

The graph of SomeGraphs.jl's structs of a `graph` of the schema, of the type named after its data (e.g.
`PointsGraphData` for a `PointsGraph`). A field of the schema which SomeGraphs.jl's structs don't have (e.g. the
`fonts` of the figure) must have its default value.
"""
Base.@nospecializeinfer function some_graphs_graph(@nospecialize(graph::SomeGraphsSchema.Graph))::Graph
    # `some_graphs_struct` specializes on the graph, so the workload compiles the constructor of each struct.
    return Core.invokelatest(some_graphs_struct, graph)::Graph  # NOFLOSS
end

# The placements of the heatmap graphs of the schema, by the configuration of the graph (see `graph_placement`).
const PLACEMENT_PER_CONFIGURATION =
    WeakKeyDict{SomeGraphsSchema.HeatmapGraphConfiguration, SomeGraphsSchema.HeatmapGraphPlacement}()

# The graph of SomeGraphs.jl's structs which draws a `graph` of the schema. A heatmap gets the placement cached for the
# `graph`, if any.
Base.@nospecializeinfer function drawn_graph(@nospecialize(graph::SomeGraphsSchema.Graph))::Graph
    converted_graph = some_graphs_graph(graph)
    if graph isa SomeGraphsSchema.HeatmapGraph
        # Reading a field specializes on the graph (see `getproperty`).
        placement = get(PLACEMENT_PER_CONFIGURATION, graph.configuration, nothing)  # NOFLOSS
        if placement !== nothing
            converted_graph.configuration.final_placement = some_graphs_value(placement)
        end
    end
    return converted_graph
end

# Cache the placement which the `converted_graph` computed for a heatmap `graph` of the schema, if the `graph` has none.
Base.@nospecializeinfer function cache_drawn_placement!(
    @nospecialize(graph::SomeGraphsSchema.Graph),
    @nospecialize(converted_graph::Graph),
)::Nothing
    # Reading a field specializes on the graph (see `getproperty`).
    if graph isa SomeGraphsSchema.HeatmapGraph && !haskey(PLACEMENT_PER_CONFIGURATION, graph.configuration)  # NOFLOSS
        placement = converted_graph.configuration.final_placement  # NOFLOSS
        if placement !== nothing
            PLACEMENT_PER_CONFIGURATION[graph.configuration] = dynamic_schema_value(placement)  # NOFLOSS
        end
    end
    return nothing
end

# The value of the schema for a value of SomeGraphs.jl, as a dynamic call, as in `schema_graph`.
function dynamic_schema_value(value::Any)::Any
    return Core.invokelatest(schema_value, value)
end

# A graph of the schema draws the figure of its graph of SomeGraphs.jl's structs.
Base.@nospecializeinfer function Common.graph_to_figure(
    @nospecialize(graph::SomeGraphsSchema.Graph);
    kind::FigureKind = PlainFigure,
)::PlotlyFigure
    converted_graph = drawn_graph(graph)
    figure = graph_to_figure(converted_graph; kind)
    cache_drawn_placement!(graph, converted_graph)
    return figure
end

# A graph of the schema compiles as its graph of SomeGraphs.jl's structs.
Base.@nospecializeinfer function Common.compile_graph(
    @nospecialize(graph::SomeGraphsSchema.Graph);
    size::SomeGraphsSchema.MaybePixelSize = SomeGraphsSchema.MaybePixelSize(),
)::GraphFigure
    converted_graph = drawn_graph(graph)
    figure = compile_graph(converted_graph; size)
    cache_drawn_placement!(graph, converted_graph)
    return figure
end

function Common.schema_graph_sizes(sizes::GraphSizes)::SomeGraphsSchema.GraphSizes
    return dynamic_schema_value(sizes)::SomeGraphsSchema.GraphSizes
end

# The sizes of the figure of a graph of the schema are those of the figure of its graph of SomeGraphs.jl's structs.
Base.@nospecializeinfer function Common.graph_property(
    @nospecialize(graph::SomeGraphsSchema.Graph),
    ::Val{:sizes},
)::SomeGraphsSchema.GraphSizes
    converted_graph = drawn_graph(graph)
    sizes = converted_graph.sizes
    cache_drawn_placement!(graph, converted_graph)
    return dynamic_schema_value(sizes)::SomeGraphsSchema.GraphSizes
end

Base.@nospecializeinfer function Validations.validate(
    context::ValidationContext,
    @nospecialize(graph::SomeGraphsSchema.Graph),
)::Nothing
    validate(context, some_graphs_graph(graph))
    return nothing
end

# A part of a graph of the schema is valid if its struct of SomeGraphs.jl is.
Base.@nospecializeinfer function Validations.validate(
    context::ValidationContext,
    @nospecialize(part::Union{Common.SchemaGraphLeaf, Common.SchemaGraphContainer}),
)::Nothing
    # `some_graphs_struct` specializes on the part, so the workload compiles the constructor of each struct.
    validate(context, Core.invokelatest(some_graphs_struct, part))  # NOFLOSS
    return nothing
end

Base.@nospecializeinfer function Common.is_relevant_field(
    @nospecialize(configuration::SomeGraphsSchema.AbstractGraphConfiguration);
    path::AbstractString,
)::Bool
    # `some_graphs_value` specializes on the configuration, so the workload compiles the conversion of each kind.
    return is_relevant_field(Core.invokelatest(some_graphs_value, configuration); path)  # NOFLOSS
end

Base.@nospecializeinfer function Common.is_specified_field(
    @nospecialize(configuration::SomeGraphsSchema.AbstractGraphConfiguration);
    path::AbstractString,
)::Bool
    # `some_graphs_value` specializes on the configuration, so the workload compiles the conversion of each kind.
    return is_specified_field(Core.invokelatest(some_graphs_value, configuration); path)  # NOFLOSS
end

# The placement of a heatmap graph of the schema is computed once, and cached by its configuration.
function Heatmaps.graph_placement(graph::SomeGraphsSchema.HeatmapGraph)::SomeGraphsSchema.HeatmapGraphPlacement
    return get!(PLACEMENT_PER_CONFIGURATION, graph.configuration) do
        return dynamic_schema_value(graph_placement(some_graphs_graph(graph)))
    end
end

function Heatmaps.reset_placement!(graph::SomeGraphsSchema.HeatmapGraph)::Nothing
    delete!(PLACEMENT_PER_CONFIGURATION, graph.configuration)
    return nothing
end

function Heatmaps.reuse_placement!(
    graph::SomeGraphsSchema.HeatmapGraph,
    previous_graph::SomeGraphsSchema.HeatmapGraph,
)::Nothing
    previous_schema_placement = get(PLACEMENT_PER_CONFIGURATION, previous_graph.configuration, nothing)
    if haskey(PLACEMENT_PER_CONFIGURATION, graph.configuration) || previous_schema_placement === nothing
        return nothing
    end

    converted_graph = some_graphs_graph(graph)
    converted_previous_graph = drawn_graph(previous_graph)
    previous_placement = converted_previous_graph.configuration.final_placement
    reuse_placement!(converted_graph, converted_previous_graph)
    placement = converted_graph.configuration.final_placement
    if placement === previous_placement
        PLACEMENT_PER_CONFIGURATION[graph.configuration] = previous_schema_placement
    elseif placement !== nothing
        # A reused side is the same side placement as the previous graph's.
        schema_placement = dynamic_schema_value(placement)::SomeGraphsSchema.HeatmapGraphPlacement
        if placement.rows === previous_placement.rows
            schema_placement.rows = previous_schema_placement.rows
        end
        if placement.columns === previous_placement.columns
            schema_placement.columns = previous_schema_placement.columns
        end
        PLACEMENT_PER_CONFIGURATION[graph.configuration] = schema_placement
    end
    return nothing
end

function Heatmaps.heatmap_data_size(
    graph::SomeGraphsSchema.HeatmapGraph;
    cell_size::Union{SomeGraphsSchema.FloatSize, SomeGraphsSchema.MaybeFloatSize},
)::SomeGraphsSchema.MaybePixelSize
    converted_graph = drawn_graph(graph)
    data_size =
        heatmap_data_size(converted_graph; cell_size = GenericSize{Maybe{Float32}}(cell_size.width, cell_size.height))
    cache_drawn_placement!(graph, converted_graph)
    return dynamic_schema_value(data_size)
end

function Heatmaps.heatmap_cell_size(
    graph::SomeGraphsSchema.HeatmapGraph;
    data_size::SomeGraphsSchema.PixelSize,
)::SomeGraphsSchema.FloatSize
    converted_graph = drawn_graph(graph)
    cell_size = heatmap_cell_size(converted_graph; data_size = some_graphs_value(data_size))
    cache_drawn_placement!(graph, converted_graph)
    return SomeGraphsSchema.FloatSize(; width = cell_size.width, height = cell_size.height)
end

# The value of SomeGraphs.jl for a value of the schema: a struct or an enum of the same name, an array of converted
# elements, or the value itself.
function some_graphs_value(value::Any)::Any
    if is_schema_type(typeof(value))
        return some_graphs_struct(value)
    else
        return value
    end
end

function some_graphs_value(value::Enum)::Enum
    @assert is_schema_type(typeof(value))
    some_graphs_enum = SOME_GRAPHS_BINDINGS[Symbol(value)]
    @assert nameof(typeof(some_graphs_enum)) == nameof(typeof(value))
    return some_graphs_enum
end

# An empty array, or one of an abstract type of the schema, gets SomeGraphs.jl's element type. `map` can't tell it
# for an empty array, and gives `Any` for a mix of kinds (such as the lines of a hover).
function some_graphs_value(values::AbstractArray)::AbstractArray
    element_type = eltype(values)
    if element_type <: PLAIN_ELEMENT
        return values
    elseif element_type isa DataType &&
           is_schema_type(element_type) &&
           (isempty(values) || isabstracttype(element_type))
        return map!(some_graphs_value, similar(values, some_graphs_type_of(element_type)), values)
    else
        return map(some_graphs_value, values)
    end
end

function some_graphs_value(palette::SomeGraphsSchema.NamedPalette)::String
    return palette.name
end

function some_graphs_value(
    palette::SomeGraphsSchema.ContinuousPalette,
)::AbstractVector{<:Pair{<:Real, <:AbstractString}}
    return Pair.(palette.values, palette.colors)
end

# A categorical palette, in the palette's order.
function some_graphs_value(palette::SomeGraphsSchema.CategoricalPalette)::OrderedDict{String, String}
    return ordered_palette(palette.categories, palette.colors)
end

# A computed categorical palette, in Julia's blend. A color scale given by its values is stretched to be from 0 to 1, as
# TS stretches it.
function some_graphs_value(palette::SomeGraphsSchema.ComputedCategoricalPalette)::OrderedDict{String, String}
    numeric_palette = palette.palette
    if numeric_palette isa SomeGraphsSchema.NamedPalette
        continuous_palette = numeric_palette.name
    else
        continuous_palette = stretched_colors_scale(numeric_palette::SomeGraphsSchema.ContinuousPalette)
    end
    colors =
        julia_categorical_palette(palette.categories; palette = continuous_palette, empty_color = palette.empty_color)
    return OrderedDict{String, String}(colors)
end

# The entries of a color scale, with its values stretched to be from 0 to 1.
function stretched_colors_scale(palette::SomeGraphsSchema.ContinuousPalette)::Vector{Pair{Float32, String}}
    low_value = first(palette.values)
    high_value = last(palette.values)
    return Pair{Float32, String}[
        Float32((value - low_value) / (high_value - low_value)) => color for
        (value, color) in zip(palette.values, palette.colors)
    ]
end

# The color of each of the `categories`, in their order. This specializes on the types of the `categories` and the
# `colors`, which the schema's fields don't give.
function ordered_palette(
    categories::AbstractVector{<:AbstractString},
    colors::AbstractVector{<:AbstractString},
)::OrderedDict{String, String}
    return OrderedDict{String, String}(zip(categories, colors))
end

function some_graphs_value(metric::SomeGraphsSchema.HeatmapMetric)::Distances.PreMetric
    for (some_graphs_metric, schema_metric) in SCHEMA_METRICS
        if metric === schema_metric
            return some_graphs_metric
        end
    end
    return error("a metric which SomeGraphs.jl doesn't have: $(metric)")  # UNTESTED
end

function some_graphs_value(hover_format::SomeGraphsSchema.HoverFormat)::HoverFormat
    return some_graphs_hover_format(hover_format)
end

function some_graphs_value(line::SomeGraphsSchema.VectorHoverTexts)::AbstractVector{<:AbstractString}
    return line.texts
end

function some_graphs_value(line::SomeGraphsSchema.MatrixHoverTexts)::AbstractMatrix{<:AbstractString}
    return line.texts
end

function some_graphs_value(edge::SomeGraphsSchema.Edge)::Tuple{Int, Int}
    return (edge.source, edge.target)
end

function some_graphs_value(point::SomeGraphsSchema.Point)::Tuple{Float32, Float32}
    return (point.x, point.y)
end

function some_graphs_value(box::SomeGraphsSchema.Box)::NTuple{4, Float32}
    return (box.x0, box.x1, box.y0, box.y1)
end

# SomeGraphs.jl's struct of the same name, with the converted values of the fields of the same names. The fields which
# the schema doesn't have get their defaults. A field of the schema which SomeGraphs.jl's struct doesn't have must have
# its default value.
function some_graphs_struct(value::Any)::Any
    schema_type = typeof(value)
    type = some_graphs_type_of(schema_type)
    for name in fieldnames(schema_type)
        if (nameof(schema_type), name) in DEFAULTED_FIELDS &&
           !isequal(getfield(value, name), getfield(schema_type(), name))
            error("a field which SomeGraphs.jl's structs don't have: $(nameof(schema_type)).$(name)")
        end
    end
    field_names = Symbol[name for name in fieldnames(type) if !((nameof(type), name) in SKIPPED_FIELDS)]
    if length(field_names) == length(fieldnames(type))
        return type((some_graphs_value(getfield(value, name)) for name in field_names)...)
    else
        return type(; (name => some_graphs_value(getfield(value, name)) for name in field_names)...)
    end
end

# SomeGraphs.jl's type of the same name as a type of the schema. The two pixel sizes of the schema are aliases of the
# same struct in SomeGraphs.jl.
function some_graphs_type_of(schema_type::Type)::Type
    if schema_type === SomeGraphsSchema.PixelSize
        return PixelSize
    elseif schema_type === SomeGraphsSchema.MaybePixelSize
        return MaybePixelSize
    else
        return SOME_GRAPHS_BINDINGS[nameof(schema_type)]
    end
end

# Whether a type is defined by the schema.
function is_schema_type(type::Type)::Bool
    return parentmodule(type) === SomeGraphsSchema
end

end  # module
