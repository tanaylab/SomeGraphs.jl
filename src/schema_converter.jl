"""
Convert a graph to the structs of the SomeGraphs schema, which SomeGraphs.js renders. `SomeGraphs` doesn't re-export
this.

Each struct of SomeGraphs.jl becomes the schema's struct of the same name, field by field. The schema's constructors
convert the shorthands which SomeGraphs.jl holds (e.g. a palette given as a string, or a hover line given as a vector
of strings). The values which the schema has no shorthand for are converted here: a hover format, a metric, a palette
given as a `Dict`, and the vectors of tuples of the edges and of the polygon of a points graph.
"""
module SchemaConverter

export schema_graph

import Distances

using ..Common

import ..SomeGraphsSchema
import ..Validations.Maybe

# The fields of SomeGraphs.jl's structs which the schema doesn't have (the results of drawing), as the names of the
# struct and the field.
const SKIPPED_FIELDS =
    Set{Tuple{Symbol, Symbol}}([(:FigureConfiguration, :final_sizes), (:HeatmapGraphConfiguration, :final_placement)])

# The fields of the schema's structs which SomeGraphs.jl's structs don't have, as the names of the struct and the
# field. A converted struct gives them their defaults.
const DEFAULTED_FIELDS =
    Set{Tuple{Symbol, Symbol}}([(:FigureConfiguration, :font_family), (:FigureConfiguration, :fonts)])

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
    # Reading a field specializes on the graph (see `getproperty`).
    data_name = string(nameof(typeof(graph.data)))  # NOFLOSS
    @assert endswith(data_name, "GraphData")
    type_name = Symbol(data_name[1:(end - length("Data"))])
    # `schema_struct` specializes on the graph, so the workload compiles the constructor of each schema struct.
    converted_graph = Core.invokelatest(schema_struct, graph)::SomeGraphsSchema.Graph  # NOFLOSS
    @assert typeof(converted_graph) === getfield(SomeGraphsSchema, type_name)
    return converted_graph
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
    return SomeGraphsSchema.CategoricalPalette(; keys = collect(keys(palette)), colors = collect(values(palette)))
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
    if hover_format === DEFAULT_HOVER_FORMAT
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

# The hover format of SomeGraphs.jl which a hover format of the schema stands for.
function some_graphs_hover_format(format::SomeGraphsSchema.NumberFormat)::HoverFormat
    return number_format(; digits = format.digits, sigdigits = format.sigdigits, separated = format.separated)
end

function some_graphs_hover_format(format::SomeGraphsSchema.PercentFormat)::HoverFormat
    return percent_format(; digits = format.digits, sigdigits = format.sigdigits, separated = format.separated)
end

function some_graphs_hover_format(format::SomeGraphsSchema.ScientificFormat)::HoverFormat
    return scientific_format(; digits = format.digits, separated = format.separated)
end

function some_graphs_hover_format(format::SomeGraphsSchema.LogFormat)::HoverFormat
    log_base = format.log_base === SomeGraphsSchema.Log2Base ? Log2Base : Log10Base
    return log_hover_format(some_graphs_hover_format(format.format); log_base, percent = format.percent)
end

end  # module
