"""
Common data types and utilities for defining specific graph kinds.
"""
module Common

export AbstractGraphConfiguration
export AbstractGraphData
export AbstractPartData
export AnnotationData
export AnnotationSize
export ArrangementData
export AutomaticColors
export AxisConfiguration
export AxisPosition
export BandConfiguration
export BandsConfiguration
export BandsData
export COLOR_SCALES_LOCK
export CategoricalColors
export ColorsConfiguration
export ContinuousColors
export DEFAULT_HOVER_FORMAT
export DashDotLine
export DashLine
export DotLine
export EMPTY_CATEGORY_COLOR
export EdgePosition
export FigureConfiguration
export FigureKind
export FontConfiguration
export GenericRange
export GenericSize
export Graph
export GraphSizes
export HorizontalValues
export HoverFormat
export LegendConfiguration
export LineConfiguration
export LineStyle
export Log10Base
export Log2Base
export LogBase
export MarginsConfiguration
export MatrixEntitiesData
export MinimumPosition
export MatrixHoverLine
export MatrixHoverValues
export MatrixValuesData
export MaybePixelSize
export MaybeRange
export NAMED_COLOR_SCALES
export PixelRectangle
export PixelSize
export PlainFigure
export PlotlyFigure
export Range
export SOME_GRAPHS_SCRIPT
export ScaleConfiguration
export ScriptedFigure
export SidePlacement
export SizesConfiguration
export SolidLine
export StackFractions
export StackValues
export Stacking
export StaticFigure
export SubGraphsConfiguration
export ValuePosition
export ValuesOrientation
export VectorEntitiesData
export VectorHoverLine
export VectorHoverValues
export VectorValuesData
export VerticalValues
export ZeroPosition
export categorical_palette
export clone_graph_sharing_data
export flip_graph_axes
export flip_graph_axes!
export graph_to_figure
export graph_to_html
export graph_to_image
export graph_to_json
export is_relevant_field
export is_specified_field
export log_hover_format
export number_format
export percent_format
export save_graph
export scientific_format
export validate_graph

using Base.Multimedia
using NamedArrays
using OrderedCollections
using PlotlyBase

using ..NumberTexts
using ..Validations
using Colors
using ColorVectorSpace

import Clustering.Hclust
import JSON
import TanayLabUtilities

import ..SomeGraphsSchema
import ..Validations.Maybe

"""
The type of a rendered graph which Julia knows how to display.

A plotly figure contains everything needed to display an interactive graph (or generate a static one on disk). It can
also be converted to a JSON string for handing it over to a different programming language (e.g., to be used to display
the interactive graph in a Python Jupyter notebook, given an appropriate wrapper code).
"""
const PlotlyFigure = Plot

# The hand-written `AbstractGraphConfiguration`, which the layout reads. See the generated one.
abstract type AbstractGraphConfiguration <: Validated end

# A function is compiled once for all the kinds of configurations. It reads their fields by name, or reaches the work of
# each kind by a dynamic dispatch.
function TanayLabUtilities.Types.is_unspecialized_type(
    ::Type{<:Union{AbstractGraphConfiguration, SomeGraphsSchema.AbstractGraphConfiguration}},
)::Bool
    return true
end

# The hand-written `AbstractGraphData`, which the layout reads. See the generated one.
abstract type AbstractGraphData <: Validated end

# The hand-written `AbstractPartData`, which the layout reads. See the generated one.
abstract type AbstractPartData end

# The hand-written `Graph`, which the layout reads. See the generated one.
@kwdef mutable struct Graph{D <: AbstractGraphData, C <: AbstractGraphConfiguration} <: Validated  # NOJET
    data::D = D()
    configuration::C = C()
end

# A graph of SomeGraphs.jl's structs, or of the schema's structs (TODOX).
const AnyGraph = Union{Graph, SomeGraphsSchema.Graph}

# A function is compiled once for all the kinds of graphs. The work of each kind is reached by a dynamic dispatch.
function TanayLabUtilities.Types.is_unspecialized_type(::Type{<:AnyGraph})::Bool
    return true
end

Base.@nospecializeinfer function Base.show(io::IO, @nospecialize(graph::AnyGraph))::Nothing
    print(io, "$(typeof(graph)) (use .fig to show the graph)")
    return nothing
end

# A property is computed by the method of `graph_property` for its name. The name is a constant at almost every call,
# so it is propagated, and the method is chosen at compile time (e.g. `graph.data` is just the field). It specializes on
# the graph, so reading a field infers the field's type.
Base.@constprop :aggressive function Base.getproperty(graph::AnyGraph, property::Symbol)  # NOFLOSS
    return graph_property(graph, Val(property))
end

Base.@nospecializeinfer function graph_property(@nospecialize(graph::AnyGraph), ::Val{:fig})::PlotlyFigure
    return graph_to_figure(graph)
end

Base.@nospecializeinfer function graph_property(@nospecialize(graph::AnyGraph), ::Val{:json})::AbstractString
    return Core.invokelatest(graph_to_json, graph)::String  # NOFLOSS
end

Base.@nospecializeinfer function graph_property(@nospecialize(graph::AnyGraph), ::Val{:scripted_json})::AbstractString
    return Core.invokelatest(graph_to_json, graph; kind = ScriptedFigure)::String  # NOFLOSS
end

Base.@nospecializeinfer function graph_property(@nospecialize(graph::AnyGraph), ::Val{:html})::String
    return graph_to_html(graph)
end

Base.@nospecializeinfer function graph_property(@nospecialize(graph::AnyGraph), ::Val{:standalone_html})::String
    return graph_to_html(graph; standalone = true)
end

Base.@nospecializeinfer function graph_property(@nospecialize(graph::AnyGraph), ::Val{:svg})::AbstractString
    return String(graph_to_image(graph; format = "svg"))
end

Base.@nospecializeinfer function graph_property(@nospecialize(graph::AnyGraph), ::Val{:png})::Vector{UInt8}
    return graph_to_image(graph; format = "png")
end

# Any other property is a field, of whatever type it has. It specializes on the graph, so it infers the field's type.
function graph_property(graph::AnyGraph, ::Val{name}) where {name}  # NOFLOSS
    return getfield(graph, name)
end

function Validations.validate(context::ValidationContext, graph::Graph)::Nothing  # NOFLOSS
    validate_field(context, "data", graph.data)
    validate_field(context, "configuration", graph.configuration)
    validate_graph(graph)
    return nothing
end

"""
    validate_graph(::Graph)::Maybe{AbstractString}

Validate that the combination of data and configuration in a graph is valid, after validating each one separately. This
isn't invoked manually, instead it is called by the overall `validate` of the graph. It is provided (with a default
empty implementation) to allow for type-specific validations.
"""
function validate_graph(::Graph)::Maybe{AbstractString}  # NOT COMPILED # NOFLOSS
    return nothing
end

# The method `visit_graph_parts(visitor, part, visited)` calls the `visitor` on a `part` of a `Graph` (or on the whole
# graph), and on every struct it holds, unless it is in the `visited` set. The walk doesn't go into a leaf: the struct
# of a role, such as an `AxisConfiguration` or a `VectorValuesData`, which a visitor handles whole (e.g. together with
# its scale). The public `visit_graph_parts(visitor, target)` starts a walk with an empty set.
#
# Each struct of this package which a graph or a view may hold has a method of its own, defined right after it. A leaf's
# method calls `visit_graph_leaf`. Any other struct's method calls `visit_graph_fields`, which also walks its fields, so
# a new field is walked without further code. There is no fallback, so a walk which reaches a struct without a method is
# an error.
function visit_graph_parts end

"""
    visit_graph_fields(visitor::Function, container::Any, visited::Base.IdSet)::Nothing

Call the `visitor` on the `container`, then walk the parts held in its fields (see [`visit_graph_parts`](@ref)): each
field holding a struct of this package, or a vector of them. Any other field (a number, a string, an enum, a vector of
numbers, ...) holds no parts.
"""
Base.@nospecializeinfer function visit_graph_fields(
    visitor::Function,
    @nospecialize(container::Any),
    visited::Base.IdSet,
)::Nothing
    # `is_graph_part_visited` specializes on the container, so the workload compiles its check for each kind of part.
    if !is_graph_part_visited(container, visited)  # NOFLOSS
        visitor(container)
        for name in fieldnames(typeof(container))
            value = getfield(container, name)
            if is_graph_part(value)
                visit_graph_parts(visitor, value, visited)
            elseif value isa AbstractVector && is_graph_part_type(eltype(value))
                for item in value
                    visit_graph_parts(visitor, item, visited)
                end
            end
        end
    end
    return nothing
end

"""
    visit_graph_leaf(visitor::Function, leaf::Any, visited::Base.IdSet)::Nothing

Call the `visitor` on a `leaf` part of a graph (see [`visit_graph_parts`](@ref)), unless it was already visited.
"""
function visit_graph_leaf(visitor::Function, leaf::Any, visited::Base.IdSet)::Nothing
    if !is_graph_part_visited(leaf, visited)
        visitor(leaf)
    end
    return nothing
end

# Whether the `part` was already visited, adding it to the set if it wasn't. Identity is what matters here, since two
# distinct empty parts compare equal.
function is_graph_part_visited(part::Any, visited::Base.IdSet)::Bool
    if part in visited
        return true
    end
    push!(visited, part)
    return false
end

# Whether the `value` is a part of a graph: a struct of this package, other than an enum.
function is_graph_part(value::Any)::Bool
    return is_graph_part_type(typeof(value))
end

function is_graph_part_type(type::Type)::Bool
    return isstructtype(type) && !(type <: Enum) && Base.moduleroot(parentmodule(type)) === Base.moduleroot(@__MODULE__)
end

# The structs of the schema which a visitor handles whole, as the leaves of this package of the same names.
const SchemaGraphLeaf = Union{
    SomeGraphsSchema.ScaleConfiguration,
    SomeGraphsSchema.AxisConfiguration,
    SomeGraphsSchema.LegendConfiguration,
    SomeGraphsSchema.SizesConfiguration,
    SomeGraphsSchema.ColorsConfiguration,
    SomeGraphsSchema.VectorValuesData,
    SomeGraphsSchema.VectorEntitiesData,
    SomeGraphsSchema.ArrangementData,
    SomeGraphsSchema.MatrixValuesData,
    SomeGraphsSchema.MatrixEntitiesData,
}

# The other structs of the schema which a graph holds.
const SchemaGraphContainer = Union{
    SomeGraphsSchema.Graph,
    SomeGraphsSchema.AbstractGraphData,
    SomeGraphsSchema.AbstractGraphConfiguration,
    SomeGraphsSchema.AbstractPartData,
    SomeGraphsSchema.PixelSize,
    SomeGraphsSchema.MaybePixelSize,
    SomeGraphsSchema.MarginsConfiguration,
    SomeGraphsSchema.FontConfiguration,
    SomeGraphsSchema.BundledFont,
    SomeGraphsSchema.FigureConfiguration,
    SomeGraphsSchema.LineConfiguration,
    SomeGraphsSchema.BandConfiguration,
    SomeGraphsSchema.BandsConfiguration,
    SomeGraphsSchema.BandsData,
    SomeGraphsSchema.AnnotationData,
    SomeGraphsSchema.AnnotationSize,
    SomeGraphsSchema.SubGraphsConfiguration,
    SomeGraphsSchema.ScattersConfiguration,
    SomeGraphsSchema.LabelsConfiguration,
    SomeGraphsSchema.PointsData,
    SomeGraphsSchema.BordersData,
    SomeGraphsSchema.Edge,
    SomeGraphsSchema.EdgesData,
    SomeGraphsSchema.Box,
    SomeGraphsSchema.Point,
    SomeGraphsSchema.SelectionData,
    SomeGraphsSchema.BarsConfiguration,
    SomeGraphsSchema.DistributionConfiguration,
    SomeGraphsSchema.HeatmapSideConfiguration,
    SomeGraphsSchema.EntriesConfiguration,
    SomeGraphsSchema.HeatmapSideData,
}

Base.@nospecializeinfer function visit_graph_parts(
    visitor::Function,
    @nospecialize(part::SchemaGraphLeaf),
    visited::Base.IdSet,
)::Nothing
    # `visit_graph_leaf` specializes on the part, so the workload compiles its check for each kind of leaf.
    Core.invokelatest(visit_graph_leaf, visitor, part, visited)  # NOFLOSS
    return nothing
end

Base.@nospecializeinfer function visit_graph_parts(
    visitor::Function,
    @nospecialize(part::SchemaGraphContainer),
    visited::Base.IdSet,
)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

"""
    save_graph(graph::Graph; output_file::AbstractString, standalone::Bool = false)::Nothing

Save the graph to a file. Unlike the Plotly `savefig` function, this function will actually obey the `width` and
`height` parameters specified in the graph's configuration. The format is deduced from the suffix of the file name. An
`.html` file is the page [`graph_to_html`](@ref) gives, which includes plotly.js if `standalone`. The downloads of the
page are named by the file's name, without its `.html` (or `.standalone.html`, for a standalone page).
"""
Base.@nospecializeinfer function save_graph(
    @nospecialize(graph::AnyGraph);
    output_file::AbstractString,
    standalone::Bool = false,
)::Nothing
    if endswith(output_file, ".html")
        suffix = standalone && endswith(output_file, ".standalone.html") ? ".standalone.html" : ".html"
        base_path = output_file[1:(end - length(suffix))]
        write(output_file, graph_to_html(graph; standalone, base_path))
    else
        write(output_file, graph_to_image(graph; format = splitext(output_file)[2][2:end]))
    end
    return nothing
end

# Plotly's default size of a graph, in pixels.
const PLOTLY_DEFAULT_WIDTH = 700
const PLOTLY_DEFAULT_HEIGHT = 450

"""
    graph_to_image(graph::Graph; format::AbstractString)::Vector{UInt8}

Render a graph as a static image in the `format`, which is `"svg"`, `"png"` or `"pdf"`, in memory. Any other format is
an `ArgumentError`. Unlike the Plotly `savefig` function, this obeys the `size` of the graph's figure configuration: the
image is exactly that size. A graph which doesn't set them gets Plotly's default size (700 by 450 pixels), as an
interactive graph does, unless its content needs a larger figure (see
[`GraphSizes`](@ref SomeGraphs.SomeGraphsSchema.GraphSizes)). Rendering an image starts a headless Chrome, which is slow
the first time (see [`SomeGraphs.ExportDriver`](@ref)).

An SVG or a PNG image also holds where the graph's data is drawn in it (the `used_data` of its
[`GraphSizes`](@ref SomeGraphs.SomeGraphsSchema.GraphSizes)), so tools can align the data areas of several graphs. An
SVG holds it as the attributes `sg:data-left`, `sg:data-top`, `sg:data-width` and `sg:data-height` of its root, in the
namespace `xmlns:sg="https://github.com/tanaylab/SomeGraphs.jl"`. A PNG holds it as text (`tEXt`) chunks with the same
keywords. The values are whole pixels, from the image's top-left corner.

You can just write `graph.svg` (as a string) or `graph.png` instead.
"""
function graph_to_image end

"""
    graph_to_html(
        graph::Graph;
        standalone::Bool = false,
        base_path::Maybe{AbstractString} = nothing,
    )::String

Render a graph as an HTML page, which shows the interactive graph as SomeGraphs.js draws it (see "Pages" in its usage
page). The page loads plotly.js and SomeGraphs.js from the internet, unless it is `standalone`, and then it includes
them (a few megabytes), so it works offline. This is what [`save_graph`](@ref) writes to an `.html` file. The graph
fills the page, and is drawn again when the window is resized. The page's title is the figure's title.

The page's download button writes the graph as an image or as a page. The `base_path` names these files: each file's
name is the base path's last part, plus the format's suffix. By default, the name is that of the graph's kind (e.g.
`heatmap`).

The page's `<body>` holds where the graph's data is drawn as the attributes `data-left`, `data-top`, `data-width` and
`data-height`, in whole pixels from the figure's top-left corner, as for an image (see [`graph_to_image`](@ref)). They
follow the window's size.

A heatmap's page holds its placement (see [`graph_placement`](@ref SomeGraphs.Heatmaps.graph_placement)), so the page
doesn't place it again. The export page of SomeGraphs.js computes this placement. So writing a heatmap's page
starts the export driver's Chrome, if it doesn't run (see [`SomeGraphs.ExportDriver`](@ref)).

You can just write `graph.html` (or `graph.standalone_html`) instead.
"""
function graph_to_html end

include_dependency(joinpath(@__DIR__, "some_graphs.js"))

"""
The JavaScript which completes a `ScriptedFigure` (see [`FigureKind`](@ref)) once a browser draws it. It defines
`some_graphs_attach(graph, plotly)`, which applies this to a drawn Plotly graph element. The `plotly` is the copy of
Plotly which drew the graph, by default the global `Plotly` (a page may hold several copies). It does three things, each
only to a graph which needs it:

  - It keeps the sizes given in pixels (e.g. the gaps between the groups of a heatmap) exact, whatever the size the
    graph is drawn at.
  - It keeps the plot area of a graph with the same scale and explicit ranges on both axes at the size the scale
    allows, at the left, with its legends and color scales right after it, whatever the width it is drawn at.
  - It builds the hover of each cell of a heatmap, which a scripted figure doesn't hold.

It is exposed so front ends which show a scripted figure (e.g. a notebook widget) can complete it.
"""
const SOME_GRAPHS_SCRIPT = read(joinpath(@__DIR__, "some_graphs.js"), String)

# The key of a trace's `meta` holding what the script needs to build the trace's hovers.
const SOME_GRAPHS_HOVERS_KEY = "some_graphs_hovers"

# The key of a layout's `meta` holding what the script needs to keep the figure's pixel sizes exact (see
# `PixelPatches`).
const SOME_GRAPHS_PIXELS_KEY = "some_graphs_pixels"

# The key of a layout's `meta` holding where the script keeps each positioned axis line, in the values of the other
# axis, as a zoom or a pan (or Plotly keeping the same scale) changes the other axis' range or domain (see
# `axis_line_place`).
const SOME_GRAPHS_AXIS_LINES_KEY = "some_graphs_axis_lines"

# The key of a layout's `meta` holding what the script needs to place the labels of the points again, for the plot area
# as Plotly draws it (see `set_layout_point_labels_meta!`).
const SOME_GRAPHS_LABELS_KEY = "some_graphs_labels"

"""
The kind of figure which [`graph_to_figure`](@ref) builds:

`PlainFigure` - A complete figure, which plain Plotly shows as is. This is what `graph.fig` and `graph.json` give.

`ScriptedFigure` - A figure which [`SOME_GRAPHS_SCRIPT`](@ref) completes in the browser. This is what
`graph.scripted_json` gives. A heatmap's figure is much smaller, since the script
builds the hover of each cell. Shown by Plotly without the script, a cell's hover shows only its value.

`StaticFigure` - A figure for a static image, which Plotly draws (e.g. by its `toImage`). A heatmap's figure has no
hovers for its cells, since an image shows no hovers. An image is drawn at the figure's final size. A scatter graph
with the same scale and explicit ranges on both axes is laid out for that size, as if its figure's size were given.

A plain or a scripted figure has a layout `uirevision`. It changes only when the graph's data, the scales of its axes,
or their ranges change. When Plotly draws a new figure with the same `uirevision` in place of an old one
(`Plotly.react`), it keeps the user's zoom and the traces they hid.
"""
@enum FigureKind PlainFigure ScriptedFigure StaticFigure

"""
    graph_to_figure(graph::Graph; kind::FigureKind = PlainFigure)::PlotlyFigure

Render a graph given its data and configuration, as the `kind` of figure (see [`FigureKind`](@ref)). Technically this
just converts the graph to a [`PlotlyFigure`](@ref) which Julia knows how display for us, rather than actually display
the graph. The implementation depends on the specific graph kind.

You can just write `graph.fig` instead of `graph_to_figure(graph)`.

!!! note

    When saving a figure to a file, Plotly in its infinite wisdom ignores the graph's figure `size` specified
    inside the figure, (except for saving HTML file). You should therefore use [`save_graph`](@ref) rather than call
    `savefig` on the result of `graph_to_figure`.
"""
function graph_to_figure end

"""
    graph_to_json(graph::Graph; kind::FigureKind = PlainFigure)::AbstractString

Render a graph given its data and configuration, as a JSON string describing the Plotly figure (`kind` as in
[`graph_to_figure`](@ref)). Since this is plain text, it can be handed to any other programming language that has a
Plotly binding (e.g., to display the interactive graph in a Python or R Jupyter notebook).

You can just write `graph.json` instead of `graph_to_json(graph)`.

!!! note

    Plotly ignores the graph's figure `size` when rendering the figure, so whoever displays this JSON is
    responsible for applying them (they are also included in the JSON `layout`).
"""
function graph_to_json(graph::AnyGraph; kind::FigureKind = PlainFigure)::AbstractString  # NOFLOSS
    return figure_json(graph_to_figure(graph; kind))
end

# The JSON text of a `figure`, exactly as `JSON.json` writes it: its `config` (see `config_fields`), its traces
# (`data`), its (empty) `frames` and its `layout`, each as PlotlyBase lowers it, with the keys of each dictionary
# sorted. Each value is written by a method of `write_json` for its concrete type (see `write_json_value`), so no code
# over `Any` values is compiled. Packages loaded later invalidate such code, as they do to JSON.jl's writer and to
# PlotlyBase's lowering.
function figure_json(figure::PlotlyFigure)::String
    @assert isempty(figure.frames)
    io = IOBuffer()
    write(io, "{\"config\":")
    write_json(io, config_fields(figure.config))
    write(io, ",\"data\":")
    write_json(io, figure.data)
    write(io, ",\"frames\":[],\"layout\":")
    write_json(io, pairs(figure.layout))
    write(io, UInt8('}'))
    return String(take!(io))
end

# The fields of a `config` which aren't `nothing`, as PlotlyBase lowers it, and two which PlotlyBase's `PlotConfig` has
# no field for. `doubleClick: "reset"`: a double click resets the axes, as the modebar's "Reset axes" button does,
# rather than alternate with fitting them to the data. Both reset them to the ranges of the first figure Plotly drew in
# the element, so a host draws a figure with another `uirevision` anew (see `SOME_GRAPHS_SCRIPT`). `showSendToCloud:
# false`: the modebar has no "Share chart" button, which would post the figure, data included, to Plotly's cloud.
function config_fields(config::PlotConfig)::Dict{Symbol, Any}
    fields = Dict{Symbol, Any}(:doubleClick => "reset", :showSendToCloud => false)
    for name in fieldnames(PlotConfig)
        value = getfield(config, name)
        if value !== nothing
            fields[name] = value
        end
    end
    return fields
end

# A dictionary, with its keys sorted, as `JSON.json` sorts the keys of any `Dict`.
function write_json(io::IOBuffer, dict::Dict)::Nothing
    entries = Pair{String, Any}[Pair{String, Any}(json_key(key), value) for (key, value) in dict]
    sort!(entries; by = first)
    write(io, UInt8('{'))
    for (index, (key, value)) in enumerate(entries)
        if index > 1
            write(io, UInt8(','))
        end
        write_json(io, key)
        write(io, UInt8(':'))
        write_json_value(io, value)
    end
    write(io, UInt8('}'))
    return nothing
end

function json_key(key::Symbol)::String
    return String(key)
end

function json_key(key::AbstractString)::String
    return String(key)
end

# A vector or a tuple is an array of its elements, and a matrix is an array of its columns, as `JSON.json` writes them.
function write_json(io::IOBuffer, values::Union{AbstractVector, Tuple})::Nothing
    write(io, UInt8('['))
    for (index, value) in enumerate(values)
        if index > 1
            write(io, UInt8(','))
        end
        write_json_value(io, value)
    end
    write(io, UInt8(']'))
    return nothing
end

function write_json(io::IOBuffer, matrix::AbstractMatrix)::Nothing
    write(io, UInt8('['))
    for column in axes(matrix, 2)
        if column > first(axes(matrix, 2))
            write(io, UInt8(','))
        end
        write_json(io, view(matrix, :, column))
    end
    write(io, UInt8(']'))
    return nothing
end

# A string escapes its quotes, its backslashes and its control characters, byte by byte, as `JSON.json` does. A string
# whose code units aren't bytes (e.g. one from Python) is written as a `String`.
function write_json(io::IOBuffer, text::AbstractString)::Nothing
    if codeunit(text) !== UInt8
        write_json(io, String(text))  # UNTESTED
        return nothing  # UNTESTED
    end
    write(io, UInt8('"'))
    for byte in codeunits(text)
        if byte == UInt8('"')
            write(io, "\\\"")
        elseif byte == UInt8('\\')
            write(io, "\\\\")
        elseif byte == UInt8('\b')
            write(io, "\\b")
        elseif byte == UInt8('\f')
            write(io, "\\f")
        elseif byte == UInt8('\n')
            write(io, "\\n")
        elseif byte == UInt8('\r')
            write(io, "\\r")
        elseif byte == UInt8('\t')
            write(io, "\\t")
        elseif byte < 0x20 || byte == 0x7f
            write(io, "\\u00", string(byte; base = 16, pad = 2))
        else
            write(io, byte)
        end
    end
    write(io, UInt8('"'))
    return nothing
end

# A number is the shortest decimal which reads back as the same value, as `JSON.json` writes it.
function write_json(io::IOBuffer, value::Union{Float32, Float64})::Nothing
    if !isfinite(value)
        throw(ArgumentError("can't write a non-finite number in JSON: $(value)"))
    end
    print(io, value)
    return nothing
end

# Write the JSON text of a value in a figure, by its concrete type. A type a figure doesn't hold is an error.
Base.@nospecializeinfer function write_json_value(io::IOBuffer, @nospecialize(value))::Nothing
    if value isa String
        write_json(io, value)
    elseif value isa Float32
        write_json(io, value)
    elseif value isa Float64
        write_json(io, value)
    elseif value isa Bool
        write(io, value ? "true" : "false")
    elseif value isa Int64
        write(io, string(value))
    elseif value isa Int32
        write(io, string(value))
    elseif value === nothing || value === missing
        write(io, "null")
    elseif value isa Symbol
        write_json(io, String(value))
    elseif value isa Dict
        write_json(io, value)
    elseif value isa Template
        write(io, "{\"data\":")
        write_json(io, value.data)
        write(io, ",\"layout\":")
        write_json(io, pairs(value.layout))
        write(io, UInt8('}'))
    elseif value isa Union{GenericTrace, Shape}
        write_json(io, pairs(value))
    elseif value isa AbstractString
        write_json(io, value)
    elseif value isa Union{AbstractVector, AbstractMatrix, Tuple}
        write_json(io, value)
    else
        throw(ArgumentError("can't write a $(typeof(value)) in a figure's JSON"))
    end
    return nothing
end

"""
    flip_graph_axes(graph::Graph)::Graph

Return a new graph with the axes flipped (X <-> Y for scatter/line graphs, rows <-> columns for heatmap graphs). The
returned graph shares storage of arrays and configuration objects from the original graph where possible. Matrices are
transposed using zero-copy views (`transpose` for numeric, `PermutedDimsArray` for non-numeric).

The diagonal bands of a scatter/line graph flip across the X = Y line. The low and high bands swap. Each offset is
negated, or inverted on a log scale.
"""
Base.@nospecializeinfer function flip_graph_axes(  # NOT COMPILED
    @nospecialize(_graph::Graph),  # NOLINT
)::Graph end  # NOJET

"""
    flip_graph_axes!(graph::Graph)::Graph

Flip the axes of the given graph in-place (X <-> Y for scatter/line graphs, rows <-> columns for heatmap graphs) and
return it. Matrices are transposed using zero-copy views (`transpose` for numeric, `PermutedDimsArray` for non-numeric).
The diagonal bands flip as in [`flip_graph_axes`](@ref).
"""
Base.@nospecializeinfer function flip_graph_axes!(  # NOT COMPILED
    @nospecialize(_graph::Graph),  # NOLINT
)::Graph end  # NOJET

"""
    clone_graph_sharing_data(graph::Graph)::Graph

Return a copy of the `graph` which shares its data values (its vectors, matrices, trees, ...) and nothing else. Any
field of the copy, in its data or its configuration, can be set without changing the `graph`. Changing a data value in
place changes both graphs. Since the copy has the same data values,
[`reuse_placement!`](@ref SomeGraphs.Heatmaps.reuse_placement!) can reuse the placement of a heatmap for it after
changing only how it looks.
"""
Base.@nospecializeinfer function clone_graph_sharing_data(@nospecialize(graph::AnyGraph))::AnyGraph
    shared_values = IdDict{Any, Any}()
    # Reading a field specializes on the graph (see `getproperty`).
    share_data_values!(shared_values, graph.data)  # NOFLOSS
    return Base.deepcopy_internal(graph, shared_values)
end

# Make a `deepcopy` given the `shared_values` keep the data values held by the `part` of the data of a graph, and by
# the parts it holds, as they are.
function share_data_values!(shared_values::IdDict{Any, Any}, part::Any)::Nothing
    for name in fieldnames(typeof(part))
        if isdefined(part, name)
            value = getfield(part, name)
            if is_graph_part(value)
                share_data_values!(shared_values, value)
            elseif value isa AbstractVector && is_graph_part_type(eltype(value))
                for item in value
                    share_data_values!(shared_values, item)
                end
            else
                share_value!(shared_values, value)
            end
        end
    end
    return nothing
end

# Make a `deepcopy` given the `shared_values` keep the `value` as it is: a mutable one itself, and an immutable one by
# its fields.
function share_value!(shared_values::IdDict{Any, Any}, value::Any)::Nothing
    if ismutable(value)
        shared_values[value] = value
    elseif !isbits(value)
        for name in fieldnames(typeof(value))
            if isdefined(value, name)
                share_value!(shared_values, getfield(value, name))
            end
        end
    end
    return nothing
end

# The hand-written `MarginsConfiguration`, which the layout reads. See the generated one.
@kwdef mutable struct MarginsConfiguration <: Validated
    left::Int = 10
    bottom::Int = 10
    right::Int = 10
    top::Int = 10
end

function visit_graph_parts(visitor::Function, part::MarginsConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, margins_configuration::MarginsConfiguration)::Nothing
    for (field, value) in (
        ("left", margins_configuration.left),
        ("right", margins_configuration.right),
        ("bottom", margins_configuration.bottom),
        ("top", margins_configuration.top),
    )
        validate_in(context, field) do
            validate_is_at_least(context, value, 0)
            return nothing
        end
    end
    return nothing
end

# The hand-written `FontConfiguration`, which the layout reads. See the generated one.
@kwdef mutable struct FontConfiguration <: Validated
    size::Int = 12
    is_bold::Bool = false
    is_italic::Bool = false
end

function visit_graph_parts(visitor::Function, part::FontConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, font_configuration::FontConfiguration)::Nothing
    validate_in(context, "size") do
        validate_is_above(context, font_configuration.size, 0)
        return nothing
    end
    return nothing
end

# Whether a `font_configuration` is left at the `default_configuration` of its field.
function is_default_font(font_configuration::FontConfiguration, default_configuration::FontConfiguration)::Bool
    return font_configuration.size == default_configuration.size &&
           font_configuration.is_bold == default_configuration.is_bold &&
           font_configuration.is_italic == default_configuration.is_italic
end

"""
    @kwdef mutable struct GenericSize{T}
        width::T
        height::T
    end

A `width` and a `height`, of any type `T`.
"""
@kwdef mutable struct GenericSize{T}
    width::T
    height::T
end

# The hand-written `PixelSize`, which the layout reads. See the generated one.
const PixelSize = GenericSize{Int}

# The hand-written `MaybePixelSize`, which the layout reads. See the generated one.
const MaybePixelSize = GenericSize{Maybe{Int}}

function GenericSize{Maybe{Int}}(; width::Maybe{Integer} = nothing, height::Maybe{Integer} = nothing)::MaybePixelSize
    return GenericSize{Maybe{Int}}(width, height)
end

function visit_graph_parts(visitor::Function, part::GenericSize, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

"""
    @kwdef mutable struct GenericRange{T}
        minimum::T
        maximum::T
    end

A `minimum` and a `maximum`, of any type `T`. Use the aliases [`Range`](@ref) and [`MaybeRange`](@ref).
"""
@kwdef mutable struct GenericRange{T}
    minimum::T
    maximum::T
end

"""
A [`GenericRange`](@ref) of values (fully specified).
"""
const Range = GenericRange{Float32}

"""
A [`GenericRange`](@ref) of values (possibly partially specified). A bound which is `nothing` isn't given. By default,
neither is given.
"""
const MaybeRange = GenericRange{Maybe{Float32}}

function GenericRange{Maybe{Float32}}(; minimum::Maybe{Real} = nothing, maximum::Maybe{Real} = nothing)::MaybeRange
    return GenericRange{Maybe{Float32}}(minimum, maximum)
end

# The bounds are rounded outward to `Float32`, so the range covers the values it is made from. Rounding to the nearest
# `Float32` could put the range a hair inside an extreme value, and Plotly would then hide that value's point.
function GenericRange{Float32}(; minimum::Real, maximum::Real)::Range
    return GenericRange{Float32}(Float32(minimum, RoundDown), Float32(maximum, RoundUp))
end

# The hand-written `PixelRectangle`, which the layout reads. See the generated one.
@kwdef struct PixelRectangle
    left::Int
    top::Int
    width::Int
    height::Int
end

function visit_graph_parts(visitor::Function, part::PixelRectangle, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

# The hand-written `GraphSizes`, which the layout reads. See the generated one.
@kwdef struct GraphSizes
    figure::PixelSize
    plot::PixelRectangle
    data::PixelRectangle
    used_data::PixelRectangle
    net_data::PixelSize
    minimal::PixelSize
end

function visit_graph_parts(visitor::Function, part::GraphSizes, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

# The hand-written `FigureConfiguration`, which the layout reads. See the generated one.
@kwdef mutable struct FigureConfiguration <: Validated
    margins::MarginsConfiguration = MarginsConfiguration()
    size::MaybePixelSize = MaybePixelSize()
    data_size::MaybePixelSize = MaybePixelSize()
    minimal_net_data_size::PixelSize = PixelSize(100, 100)
    background_color::String = "white"
    paper_color::String = "white"
    title_font::FontConfiguration = FontConfiguration(; size = 17, is_bold = true)
    legends_gap::Int = 10
    final_sizes::Maybe{GraphSizes} = nothing
end

function visit_graph_parts(visitor::Function, part::FigureConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

Base.@nospecializeinfer function graph_property(@nospecialize(graph::Graph), ::Val{:sizes})::GraphSizes
    # Reading a field specializes on the graph (see `getproperty`).
    if graph.configuration.figure.final_sizes === nothing  # NOFLOSS
        graph_to_figure(graph)
    end
    final_sizes = graph.configuration.figure.final_sizes  # NOFLOSS
    @assert final_sizes !== nothing
    return final_sizes
end

function Validations.validate(context::ValidationContext, figure_configuration::FigureConfiguration)::Nothing
    validate_field(context, "margins", figure_configuration.margins)
    for field in ("size", "data_size")
        size = getfield(figure_configuration, Symbol(field))
        validate_in(context, field) do
            validate_in(context, "width") do
                validate_is_above(context, size.width, 0)
                return nothing
            end
            validate_in(context, "height") do
                validate_is_above(context, size.height, 0)
                return nothing
            end
            return nothing
        end
    end
    for dimension in (:width, :height)
        if getfield(figure_configuration.size, dimension) !== nothing &&
           getfield(figure_configuration.data_size, dimension) !== nothing
            throw(
                ArgumentError(
                    "can't specify both $(location(context)).size.$(dimension)\n" *
                    "and $(location(context)).data_size.$(dimension)",
                ),
            )
        end
    end
    validate_in(context, "minimal_net_data_size") do
        validate_in(context, "width") do
            validate_is_above(context, figure_configuration.minimal_net_data_size.width, 0)
            return nothing
        end
        validate_in(context, "height") do
            validate_is_above(context, figure_configuration.minimal_net_data_size.height, 0)
            return nothing
        end
        return nothing
    end
    validate_field(context, "title_font", figure_configuration.title_font)
    validate_in(context, "legends_gap") do
        validate_is_at_least(context, figure_configuration.legends_gap, 0)
        return nothing
    end
    validate_in(context, "background_color") do
        validate_is_color(context, figure_configuration.background_color)
        return nothing
    end
    validate_in(context, "paper_color") do
        validate_is_color(context, figure_configuration.paper_color)
        return nothing
    end
    return nothing
end

# The hand-written `ValuesOrientation`, which the layout reads. See the generated one.
@enum ValuesOrientation HorizontalValues VerticalValues

# The hand-written `LogBase`, which the layout reads. See the generated one.
@enum LogBase Log10Base Log2Base

# The hand-written `ScaleConfiguration`, which the layout reads. See the generated one.
@kwdef mutable struct ScaleConfiguration <: Validated
    minimum::Maybe{Float32} = nothing
    maximum::Maybe{Float32} = nothing
    include_hidden::Bool = true
    log_base::Maybe{LogBase} = nothing
    log_regularization::Float32 = 0
    percent::Bool = false
    ticks_digits::Maybe{Int} = nothing
end

function Validations.validate(context::ValidationContext, scale_configuration::ScaleConfiguration)::Nothing
    for (field, value) in (
        ("minimum", scale_configuration.minimum),
        ("maximum", scale_configuration.maximum),
        ("log_regularization", scale_configuration.log_regularization),
    )
        validate_in(context, field) do
            validate_is_finite(context, value)
            return nothing
        end
    end

    validate_is_range(context, "minimum", scale_configuration.minimum, "maximum", scale_configuration.maximum)

    if scale_configuration.log_base === nothing
        if scale_configuration.log_regularization != 0
            throw(
                ArgumentError(
                    "non-zero non-log $(location(context)).log_regularization: " *
                    "$(scale_configuration.log_regularization)",
                ),
            )
        end
    else
        validate_in(context, "log_regularization") do
            validate_is_at_least(context, scale_configuration.log_regularization, 0)
            return nothing
        end
        scale_minimum = scale_configuration.minimum
        if scale_minimum !== nothing
            validate_in(context, "(minimum + log_regularization)") do
                validate_is_above(context, scale_minimum + scale_configuration.log_regularization, 0)
                return nothing
            end
        end
        scale_maximum = scale_configuration.maximum
        if scale_maximum !== nothing
            validate_in(context, "(maximum + log_regularization)") do
                validate_is_above(context, scale_maximum + scale_configuration.log_regularization, 0)
                return nothing
            end
        end
    end

    if scale_configuration.ticks_digits !== nothing
        validate_in(context, "ticks_digits") do
            validate_is_at_least(context, scale_configuration.ticks_digits, 0)
            return nothing
        end
    end

    return nothing
end

# The hand-written `AxisPosition`, which the layout reads. See the generated one.
@enum AxisPosition EdgePosition MinimumPosition ZeroPosition ValuePosition

# The hand-written `AxisConfiguration`, which the layout reads. See the generated one.
@kwdef mutable struct AxisConfiguration <: Validated
    scale::ScaleConfiguration = ScaleConfiguration()
    position::AxisPosition = EdgePosition
    position_value::Maybe{Float32} = nothing
    show_ticks::Bool = true
    ticks_angle::Maybe{Float32} = nothing
    ticks_font::FontConfiguration = FontConfiguration(; size = 12)
    show_grid::Bool = true
    grid_color::String = "lightgrey"
    title::Maybe{String} = nothing
    title_font::FontConfiguration = FontConfiguration(; size = 14, is_bold = true)
end

function visit_graph_parts(visitor::Function, part::AxisConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_leaf(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, axis_configuration::AxisConfiguration)::Nothing
    validate_field(context, "scale", axis_configuration.scale)

    if axis_configuration.position == ValuePosition
        if axis_configuration.position_value === nothing
            throw(ArgumentError("must specify $(location(context)).position_value for a ValuePosition"))
        end
        validate_in(context, "position_value") do
            validate_is_finite(context, axis_configuration.position_value)
            return nothing
        end
    elseif axis_configuration.position_value !== nothing
        throw(ArgumentError("can't specify $(location(context)).position_value w/o a ValuePosition"))
    end

    if axis_configuration.ticks_angle !== nothing
        validate_in(context, "ticks_angle") do
            validate_is_finite(context, axis_configuration.ticks_angle)
            validate_is_at_least(context, axis_configuration.ticks_angle, -90)
            validate_is_at_most(context, axis_configuration.ticks_angle, 90)
            return nothing
        end
    end

    validate_field(context, "ticks_font", axis_configuration.ticks_font)

    validate_in(context, "grid_color") do
        validate_is_color(context, axis_configuration.grid_color)
        return nothing
    end

    validate_field(context, "title_font", axis_configuration.title_font)

    return nothing
end

# The hand-written `LineStyle`, which the layout reads. See the generated one.
@enum LineStyle SolidLine DashLine DotLine DashDotLine

# The hand-written `LineConfiguration`, which the layout reads. See the generated one.
@kwdef mutable struct LineConfiguration <: Validated
    width::Maybe{Float32} = nothing
    style::Maybe{LineStyle} = SolidLine
    is_filled::Bool = false
    color::Maybe{String} = nothing
end

function visit_graph_parts(visitor::Function, part::LineConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, line_configuration::LineConfiguration)::Nothing
    validate_in(context, "width") do
        validate_is_above(context, line_configuration.width, 0)
        return nothing
    end
    validate_in(context, "color") do
        validate_is_color(context, line_configuration.color)
        return nothing
    end
    return nothing
end

# The hand-written `BandConfiguration`, which the layout reads. See the generated one.
@kwdef mutable struct BandConfiguration <: Validated
    offset::Maybe{Float32} = nothing
    line::LineConfiguration = LineConfiguration()
end

function visit_graph_parts(visitor::Function, part::BandConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(
    context::ValidationContext,
    band_configuration::BandConfiguration,
    axis_configuration::Maybe{AxisConfiguration} = nothing,
)::Nothing
    validate_in(context, "offset") do
        validate_is_finite(context, band_configuration.offset)
        if axis_configuration !== nothing && axis_configuration.scale.log_base !== nothing
            validate_is_above(context, band_configuration.offset, 0)
        end
        return nothing
    end

    validate_field(context, "line", band_configuration.line)

    return nothing
end

# The hand-written `BandsConfiguration`, which the layout reads. See the generated one.
@kwdef mutable struct BandsConfiguration <: Validated
    low::BandConfiguration = BandConfiguration(; line = LineConfiguration(; style = DotLine))
    middle::BandConfiguration = BandConfiguration()
    high::BandConfiguration = BandConfiguration(; line = LineConfiguration(; style = DashLine))
end

function visit_graph_parts(visitor::Function, part::BandsConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(
    context::ValidationContext,
    bands_configuration::BandsConfiguration,
    axis_configuration::Maybe{AxisConfiguration} = nothing,
)::Nothing
    for (field, band_configuration) in
        (("low", bands_configuration.low), ("middle", bands_configuration.middle), ("high", bands_configuration.high))
        validate_field(context, field, band_configuration, axis_configuration)
    end

    validate_is_range(
        context,
        "low.offset",
        bands_configuration.low.offset,
        "middle.offset",
        bands_configuration.middle.offset,
    )

    validate_is_range(
        context,
        "middle.offset",
        bands_configuration.middle.offset,
        "high.offset",
        bands_configuration.high.offset,
    )

    validate_is_range(
        context,
        "low.offset",
        bands_configuration.low.offset,
        "high.offset",
        bands_configuration.high.offset,
    )

    return nothing
end

# The hand-written `BandsData`, which the layout reads. See the generated one.
@kwdef mutable struct BandsData
    low_offset::Maybe{Float32} = nothing
    middle_offset::Maybe{Float32} = nothing
    high_offset::Maybe{Float32} = nothing
end

function visit_graph_parts(visitor::Function, part::BandsData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

# The hand-written `ContinuousColors`, which the layout reads. See the generated `ContinuousPalette`.
const ContinuousColors =
    Union{AbstractVector{<:Pair{<:Real, <:AbstractString}}, AbstractVector{<:Tuple{<:Real, <:AbstractString}}}

# The hand-written `CategoricalColors`, which the layout reads. See the generated `CategoricalPalette`.
const CategoricalColors = Union{AbstractDict{<:AbstractString, <:AbstractString}, NamedVector{<:AbstractString}}

# The palette as a dictionary, in the same order.
function categorical_colors_dict(palette::CategoricalColors)::AbstractDict{<:AbstractString, <:AbstractString}
    if palette isa NamedVector
        return OrderedDict(zip(keys(palette.dicts[1]), palette.array))  # UNTESTED
    else
        return palette
    end
end

"""
The color of the entities whose categorical value is empty, by default (see
[`AutomaticColors`](@ref SomeGraphs.SomeGraphsSchema.AutomaticColors) and [`categorical_palette`](@ref)). The `HSV`
color scale of a computed palette holds only fully saturated colors, and this isn't one of them.
"""
const EMPTY_CATEGORY_COLOR = "grey"

# The hand-written `AutomaticColors`, which the layout reads. See the generated one.
@kwdef struct AutomaticColors
    empty_color::Maybe{String} = EMPTY_CATEGORY_COLOR
end

function continuous_colors_scale(  # ONLY SEEMS UNTESTED
    colors::AbstractVector{S},
)::AbstractVector{<:Tuple{<:Real, <:AbstractString}} where {S <: AbstractString}
    size = length(colors)
    return Tuple{Float32, S}[(((index - 1) / (size - 1)), color) for (index, color) in enumerate(colors)]
end

function reverse_colors_scale(palette::ContinuousColors)::AbstractVector{<:Tuple{<:Real, <:AbstractString}}
    entry_type = eltype(palette)
    reversed_entry_type = Tuple{promote_type(Int, fieldtype(entry_type, 1)), fieldtype(entry_type, 2)}  # NOLINT
    return reverse!(reversed_values_colors_scale(reversed_entry_type, palette))
end

# The entries of the `palette` with each value replaced by one minus it, as a vector of `T`.
function reversed_values_colors_scale(::Type{T}, palette::ContinuousColors)::Vector{T} where {T <: Tuple}
    return T[(1 - value, color) for (value, color) in palette]
end

function zero_colors_scale(
    palette::ContinuousColors,
    value_fraction::AbstractFloat,
    color_fraction::AbstractFloat,
)::AbstractVector{<:Tuple{<:Real, <:AbstractString}}
    result = Vector{Tuple{AbstractFloat, AbstractString}}()

    push!(result, (0, "white"))
    push!(result, (value_fraction - 1e-6, "white"))

    is_first = true
    previous_color = nothing
    previous_value = nothing

    for (value, color) in palette
        if value <= color_fraction
            previous_color = color
            previous_value = value
            continue
        end

        if is_first
            is_first = false
            @assert previous_color !== nothing
            @assert previous_value !== nothing
            alpha = (color_fraction - previous_value) / (value - previous_value)
            if alpha > 1e-6
                previous_xyz = parse(XYZ, previous_color)
                first_middle_xyz = parse(XYZ, color)
                correct_xyz = previous_xyz * (1 - alpha) + first_middle_xyz * alpha
                correct_color = "#$(hex(correct_xyz))"
                push!(result, (value_fraction, correct_color))
            else
                # The color fraction is exactly at the previous entry, so its color starts the colored values.
                push!(result, (value_fraction, previous_color))
            end
        end

        value = (value - color_fraction) * (1 - value_fraction) / (1 - color_fraction) + value_fraction
        push!(result, (value, color))
    end

    @assert !is_first
    result[1] = (0, result[1][2])
    result[end] = (1, result[end][2])
    return result
end

function center_colors_scale(
    palette::ContinuousColors,
    value_fraction::AbstractFloat,
    color_fraction::AbstractFloat,
)::AbstractVector{<:Tuple{<:Real, <:AbstractString}}
    result = Vector{Tuple{AbstractFloat, AbstractString}}()

    is_first_in_high = true
    is_first_in_middle = true
    previous_color = nothing
    previous_value = nothing

    for (value, color) in palette
        if value <= 0.5 - color_fraction / 2
            previous_color = color
            previous_value = value
            push!(result, (value * (0.5 - value_fraction / 2) / (0.5 - color_fraction / 2), color))
            continue
        end

        if is_first_in_middle
            is_first_in_middle = false
            @assert previous_color !== nothing
            @assert previous_value !== nothing
            alpha = (0.5 - color_fraction / 2 - previous_value) / (value - previous_value)
            # If the color fraction is exactly at the previous entry, it was already placed at the value fraction.
            if alpha > 1e-6
                previous_xyz = parse(XYZ, previous_color)
                first_middle_xyz = parse(XYZ, color)
                correct_xyz = previous_xyz * (1 - alpha) + first_middle_xyz * alpha
                correct_color = "#$(hex(correct_xyz))"
                push!(result, (0.5 - value_fraction / 2, correct_color))
            end
            push!(result, (0.5 - value_fraction / 2 + 1e-6, "white"))
            push!(result, (0.5 + value_fraction / 2 - 1e-6, "white"))
        end

        if value < 0.5 + color_fraction / 2
            previous_color = color
            previous_value = value
            continue
        end

        if is_first_in_high
            is_first_in_high = false
            @assert previous_color !== nothing
            @assert previous_value !== nothing
            alpha = (0.5 + color_fraction / 2 - previous_value) / (value - previous_value)
            if alpha > 1e-6
                previous_xyz = parse(XYZ, previous_color)
                first_high_xyz = parse(XYZ, color)
                correct_xyz = previous_xyz * (1 - alpha) + first_high_xyz * alpha
                correct_color = "#$(hex(correct_xyz))"
                push!(result, (0.5 + value_fraction / 2, correct_color))
            end
        end

        value = (
            (value - (0.5 + color_fraction / 2)) * (1 - (0.5 + value_fraction / 2)) / (1 - (0.5 + color_fraction / 2)) +
            0.5 +
            value_fraction / 2
        )
        push!(result, (value, color))
    end

    @assert !is_first_in_high
    result[1] = (0, result[1][2])
    result[end] = (1, result[end][2])
    return result
end

function overflow_colors_scale(
    palette::ContinuousColors,
    value_fraction::AbstractFloat,
    overflow_color::AbstractString,
)::AbstractVector{<:Tuple{<:Real, <:AbstractString}}
    result = Vector{Tuple{AbstractFloat, AbstractString}}()

    for (value, color) in palette
        push!(result, (value * (1 - value_fraction), color))
    end

    push!(result, (1 - value_fraction + 1e-6, overflow_color))
    push!(result, (1, overflow_color))

    result[1] = (0, result[1][2])
    result[end] = (1, result[end][2])
    return result
end

function underflow_colors_scale(
    palette::ContinuousColors,
    value_fraction::AbstractFloat,
    underflow_color::AbstractString,
)::AbstractVector{<:Tuple{<:Real, <:AbstractString}}
    result = Vector{Tuple{AbstractFloat, AbstractString}}()

    push!(result, (0, underflow_color))
    push!(result, (value_fraction - 1e-6, underflow_color))

    for (value, color) in palette
        push!(result, (value * (1 - value_fraction) + value_fraction, color))
    end

    result[1] = (0, result[1][2])
    result[end] = (1, result[end][2])
    return result
end

"""
Builtin color scales from [Plotly](https://plotly.com/python/builtin-colorscales/), both linear: `Blackbody`,
`Bluered`, `Blues`, `Cividis`, `Earth`, `Electric`, `Greens`, `Greys`, `Hot`, `Jet`, `Picnic`, `Portland`, `Rainbow`,
`RdBu`, `Reds`, `Viridis`, `YlGnBu`, `YlOrRd` and cyclical: `Twilight`, `IceFire`, `Edge`, `Phase`, `HSV`, `mrybm`,
`mygbm`. In addition, `BuWtRd` which is useful for showing +/- diff values and `WtYlOrRdDm` is useful for showing
absolute values. The linear ones have the colors of plotly.js at its stops, so they look the same as plotly.js's own.

!!! note

    You would think we could just give the builtin color scale names to plotly, but it turns out that "builtin" in
    Python plotly doesn't mean "builtin" in JavaScript plotly, because "reasons". We therefore have to copy their
    definition here. An upside of having this dictionary is that you are free to insert additional named scale into
    and gain the convenience of refering to them by name (e.g., for coloring heatmap annotations).

A `_r` suffix specifies reversing the order of the scale.

You can also append a final `_z:<value_fraction>:<color_fraction>` suffix to the name. This will map values in the
bottom 0..`value_fraction` of the range to white, and map the rest of the values to the top `color_fraction`..1 range of
the scale. For example, `Blues_z:0.3:0.2` will color the bottom 30% of the values in white, and color the top 70% of the
values to the top 80% of the `Blues` scale.

A `_c:<value_fraction>:<color_fraction>` works similarly to the `_z` suffix, except that the fractions are centered on
0.5 (the middle) of the values and color ranges. This is meant to be applied when the values range is +/-Diff, and the
scale has white in the middle. For example `RdBu_c:0.3:0.2` will color the 30% of the values near the 0 middle in
white, and color the rest of the values using the top and bottom 40% of the `RdBu` scale.

An `_o:<value_fraction>:<color>` suffix maps the scale to the range 0..`1-value_fraction`, and all the values above this
to the `color`, to denote overflow (too high) values. For example, `Blues_o:0.01:magenta` will color all the values in
the bottom 99% of the values range to `Blues`, and the top 1% of the range to magenta. A `_u` suffix works similarly but
applies to the bottom range of the values.

You can combine multiple suffixes together, for example `Reds_z:0.2:0.2_o:0.01:magenta` or
`RdBu_r_c:0.2:0.2_o:0.01:magenta_u:0.01:darkgreen`.

Palettes with suffixes (including `_r`) are computed on the fly and cached for future use.

!!! note

    The implementation of the suffixes uses `1e-6` as a color difference "too small to matter". Don't use fractions this
    small in the prefixes or you will have a bad day.

!!! note

    Always hold the [`COLOR_SCALES_LOCK`](@ref) when manually accessing the `NAMED_COLOR_SCALES`, otherwise you
    *will* regret it at some point.
"""
const NAMED_COLOR_SCALES = Dict{String, ContinuousColors}([
    "Twilight" => continuous_colors_scale([
        "#e2d9e2",
        "#9ebbc9",
        "#6785be",
        "#5e43a5",
        "#421257",
        "#471340",
        "#8e2c50",
        "#ba6657",
        "#ceac94",
        "#e2d9e2",
    ]),
    "IceFire" => continuous_colors_scale([
        "#000000",
        "#001f4d",
        "#003786",
        "#0e58a8",
        "#217eb8",
        "#30a4ca",
        "#54c8df",
        "#9be4ef",
        "#e1e9d1",
        "#f3d573",
        "#e7b000",
        "#da8200",
        "#c65400",
        "#ac2301",
        "#820000",
        "#4c0000",
        "#000000",
    ]),
    "Edge" => continuous_colors_scale([
        "#313131",
        "#3d019d",
        "#3810dc",
        "#2d47f9",
        "#2593ff",
        "#2adef6",
        "#60fdfa",
        "#aefdff",
        "#f3f3f1",
        "#fffda9",
        "#fafd5b",
        "#f7da29",
        "#ff8e25",
        "#f8432d",
        "#d90d39",
        "#97023d",
        "#313131",
    ]),
    "Phase" => continuous_colors_scale([
        "rgb(167, 119, 12)",
        "rgb(197, 96, 51)",
        "rgb(217, 67, 96)",
        "rgb(221, 38, 163)",
        "rgb(196, 59, 224)",
        "rgb(153, 97, 244)",
        "rgb(95, 127, 228)",
        "rgb(40, 144, 183)",
        "rgb(15, 151, 136)",
        "rgb(39, 153, 79)",
        "rgb(119, 141, 17)",
        "rgb(167, 119, 12)",
    ]),
    "HSV" => continuous_colors_scale([
        "#ff0000",
        "#ffa700",
        "#afff00",
        "#08ff00",
        "#00ff9f",
        "#00b7ff",
        "#0010ff",
        "#9700ff",
        "#ff00bf",
        "#ff0000",
    ]),
    "mrybm" => continuous_colors_scale([
        "#f884f7",
        "#f968c4",
        "#ea4388",
        "#cf244b",
        "#b51a15",
        "#bd4304",
        "#cc6904",
        "#d58f04",
        "#cfaa27",
        "#a19f62",
        "#588a93",
        "#2269c4",
        "#3e3ef0",
        "#6b4ef9",
        "#956bfa",
        "#cd7dfe",
        "#f884f7",
    ]),
    "mygbm" => continuous_colors_scale([
        "#ef55f1",
        "#fb84ce",
        "#fbafa1",
        "#fcd471",
        "#f0ed35",
        "#c6e516",
        "#96d310",
        "#61c10b",
        "#31ac28",
        "#439064",
        "#3d719a",
        "#284ec8",
        "#2e21ea",
        "#6324f5",
        "#9139fa",
        "#c543fa",
        "#ef55f1",
    ]),
    "Blackbody" => Tuple{Float32, String}[
        (0, "rgb(0,0,0)"),
        (0.2, "rgb(230,0,0)"),
        (0.4, "rgb(230,210,0)"),
        (0.7, "rgb(255,255,255)"),
        (1, "rgb(160,200,255)"),
    ],
    "Bluered" => continuous_colors_scale(["rgb(0,0,255)", "rgb(255,0,0)"]),
    "Blues" => Tuple{Float32, String}[
        (0, "rgb(5,10,172)"),
        (0.35, "rgb(40,60,190)"),
        (0.5, "rgb(70,100,245)"),
        (0.6, "rgb(90,120,245)"),
        (0.7, "rgb(106,137,247)"),
        (1, "rgb(220,220,220)"),
    ],
    "Cividis" => continuous_colors_scale([
        "rgb(0,32,76)",
        "rgb(0,42,102)",
        "rgb(0,52,110)",
        "rgb(39,63,108)",
        "rgb(60,74,107)",
        "rgb(76,85,107)",
        "rgb(91,95,109)",
        "rgb(104,106,112)",
        "rgb(117,117,117)",
        "rgb(131,129,120)",
        "rgb(146,140,120)",
        "rgb(161,152,118)",
        "rgb(176,165,114)",
        "rgb(192,177,109)",
        "rgb(209,191,102)",
        "rgb(225,204,92)",
        "rgb(243,219,79)",
        "rgb(255,233,69)",
    ]),
    "Earth" => Tuple{Float32, String}[
        (0, "rgb(0,0,130)"),
        (0.1, "rgb(0,180,180)"),
        (0.2, "rgb(40,210,40)"),
        (0.4, "rgb(230,230,50)"),
        (0.6, "rgb(120,70,20)"),
        (1, "rgb(255,255,255)"),
    ],
    "Electric" => Tuple{Float32, String}[
        (0, "rgb(0,0,0)"),
        (0.15, "rgb(30,0,100)"),
        (0.4, "rgb(120,0,100)"),
        (0.6, "rgb(160,90,0)"),
        (0.8, "rgb(230,200,0)"),
        (1, "rgb(255,250,220)"),
    ],
    "Greens" => continuous_colors_scale([
        "rgb(0,68,27)",
        "rgb(0,109,44)",
        "rgb(35,139,69)",
        "rgb(65,171,93)",
        "rgb(116,196,118)",
        "rgb(161,217,155)",
        "rgb(199,233,192)",
        "rgb(229,245,224)",
        "rgb(247,252,245)",
    ]),
    "Greys" => continuous_colors_scale(["rgb(0,0,0)", "rgb(255,255,255)"]),
    "Hot" => Tuple{Float32, String}[
        (0, "rgb(0,0,0)"),
        (0.3, "rgb(230,0,0)"),
        (0.6, "rgb(255,210,0)"),
        (1, "rgb(255,255,255)"),
    ],
    "Jet" => Tuple{Float32, String}[
        (0, "rgb(0,0,131)"),
        (0.125, "rgb(0,60,170)"),
        (0.375, "rgb(5,255,255)"),
        (0.625, "rgb(255,255,0)"),
        (0.875, "rgb(250,0,0)"),
        (1, "rgb(128,0,0)"),
    ],
    "Picnic" => continuous_colors_scale([
        "rgb(0,0,255)",
        "rgb(51,153,255)",
        "rgb(102,204,255)",
        "rgb(153,204,255)",
        "rgb(204,204,255)",
        "rgb(255,255,255)",
        "rgb(255,204,255)",
        "rgb(255,153,255)",
        "rgb(255,102,204)",
        "rgb(255,102,102)",
        "rgb(255,0,0)",
    ]),
    "Portland" => continuous_colors_scale([
        "rgb(12,51,131)",
        "rgb(10,136,186)",
        "rgb(242,211,56)",
        "rgb(242,143,56)",
        "rgb(217,30,30)",
    ]),
    "Rainbow" => continuous_colors_scale([
        "rgb(150,0,90)",
        "rgb(0,0,200)",
        "rgb(0,25,255)",
        "rgb(0,152,255)",
        "rgb(44,255,150)",
        "rgb(151,255,0)",
        "rgb(255,234,0)",
        "rgb(255,111,0)",
        "rgb(255,0,0)",
    ]),
    "RdBu" => Tuple{Float32, String}[
        (0, "rgb(5,10,172)"),
        (0.35, "rgb(106,137,247)"),
        (0.5, "rgb(190,190,190)"),
        (0.6, "rgb(220,170,132)"),
        (0.7, "rgb(230,145,90)"),
        (1, "rgb(178,10,28)"),
    ],
    "BuWtRd" => continuous_colors_scale(["rgb(5,10,172)", "rgb(255,255,255)", "rgb(178,10,28)"]),
    "WtYlOrRdDm" => continuous_colors_scale(["white", "yellow", "orange", "darkred", "dimgray"]),
    "Reds" => Tuple{Float32, String}[
        (0, "rgb(220,220,220)"),
        (0.2, "rgb(245,195,157)"),
        (0.4, "rgb(245,160,105)"),
        (1, "rgb(178,10,28)"),
    ],
    "Viridis" => Tuple{Float32, String}[
        (0, "#440154"),
        (16 / 255, "#48186a"),
        (32 / 255, "#472d7b"),
        (48 / 255, "#424086"),
        (64 / 255, "#3b528b"),
        (80 / 255, "#33638d"),
        (96 / 255, "#2c728e"),
        (112 / 255, "#26828e"),
        (128 / 255, "#21918c"),
        (144 / 255, "#1fa088"),
        (160 / 255, "#28ae80"),
        (176 / 255, "#3fbc73"),
        (192 / 255, "#5ec962"),
        (208 / 255, "#84d44b"),
        (224 / 255, "#addc30"),
        (240 / 255, "#d8e219"),
        (1, "#fde725"),
    ],
    "YlGnBu" => continuous_colors_scale([
        "rgb(8,29,88)",
        "rgb(37,52,148)",
        "rgb(34,94,168)",
        "rgb(29,145,192)",
        "rgb(65,182,196)",
        "rgb(127,205,187)",
        "rgb(199,233,180)",
        "rgb(237,248,217)",
        "rgb(255,255,217)",
    ]),
    "YlOrRd" => continuous_colors_scale([
        "rgb(128,0,38)",
        "rgb(189,0,38)",
        "rgb(227,26,28)",
        "rgb(252,78,42)",
        "rgb(253,141,60)",
        "rgb(254,178,76)",
        "rgb(254,217,118)",
        "rgb(255,237,160)",
        "rgb(255,255,204)",
    ]),
])

"""
A global lock to use when accessing the `NAMED_COLOR_SCALES`. Always hold the [`COLOR_SCALES_LOCK`](@ref) when
manually accessing the `NAMED_COLOR_SCALES`, otherwise you *will* regret it at some point.
"""
const COLOR_SCALES_LOCK = ReentrantLock()

const CACHED_COLOR_SCALES = Dict{String, ContinuousColors}()

function ensure_cached_scale(context::ValidationContext, palette::AbstractString)::ContinuousColors
    return lock(COLOR_SCALES_LOCK) do
        actual_palette = get(CACHED_COLOR_SCALES, palette, nothing)
        if actual_palette === nothing
            parts = split(palette, "_")

            actual_palette = get(NAMED_COLOR_SCALES, parts[1], nothing)
            if actual_palette === nothing
                throw(ArgumentError("invalid $(location(context)).palette: $(parts[1])"))
            end

            for part in parts[2:end]
                pieces = split(part, ":")
                try
                    if pieces[1] == "r" && length(pieces) == 1
                        actual_palette = reverse_colors_scale(actual_palette)
                        continue
                    elseif pieces[1] == "z" && length(pieces) == 3
                        value_fraction = parse(Float32, pieces[2])
                        color_fraction = parse(Float32, pieces[3])
                        if 0 <= value_fraction < 1 && 0 <= color_fraction < 1
                            actual_palette = zero_colors_scale(actual_palette, value_fraction, color_fraction)
                            continue
                        end
                    elseif pieces[1] == "c" && length(pieces) == 3
                        value_fraction = parse(Float32, pieces[2])
                        color_fraction = parse(Float32, pieces[3])
                        if 0 <= value_fraction < 1 && 0 <= color_fraction < 1
                            actual_palette = center_colors_scale(actual_palette, value_fraction, color_fraction)
                            continue
                        end
                    elseif pieces[1] == "o" && length(pieces) == 3
                        value_fraction = parse(Float32, pieces[2])
                        color = pieces[3]
                        parse(Colorant, color)
                        if 0 <= value_fraction < 1
                            actual_palette = overflow_colors_scale(actual_palette, value_fraction, color)
                            continue
                        end
                    elseif pieces[1] == "u" && length(pieces) == 3
                        value_fraction = parse(Float32, pieces[2])
                        color = pieces[3]
                        parse(Colorant, color)
                        if 0 <= value_fraction < 1
                            actual_palette = underflow_colors_scale(actual_palette, value_fraction, color)
                            continue
                        end
                    end
                catch
                end
                throw(ArgumentError("invalid $(location(context)).palette: $(palette)"))
            end

            CACHED_COLOR_SCALES[palette] = actual_palette
        end
        return actual_palette
    end
end

"""
    categorical_palette(
        values::Union{AbstractSet{<:AbstractString}, AbstractVector{<:AbstractString}};
        palette::Union{AbstractString, ContinuousColors} = "HSV",
        empty_color::Maybe{AbstractString} = EMPTY_CATEGORY_COLOR,
    )::CategoricalColors

Given some string `values`, generate a categorical palette for them based on some continuous `palette`. This is done by
giving each unique non-empty value an index from 1 to N and then mapping the range 0 to N into the continuous palette
(adding 0 allows for safely using cyclical palettes). This palette should have as many distinct colors in it as
possible, to maximize legibility of the result; `HSV` is a good default choice.

The empty value takes none of these colors. If it is one of the `values`, it gets the `empty_color`, after the others.
If the `empty_color` is `nothing`, the `values` can't be empty.

!!! note

    This is *not* the best way to color categorical data. It is merely an adequate one for quick and dirty results. A
    manually created palette would be better for a low number of values, and for a high number of values, `HSV` uses
    only a 1D subset of the 3D color space. It would be nice to offer a robust "generate N colors most different from
    each other" function... PRs are welcome :-)
"""
function categorical_palette(
    values::Union{AbstractSet{<:AbstractString}, AbstractVector{<:AbstractString}};
    palette::Union{AbstractString, ContinuousColors} = "HSV",
    empty_color::Maybe{AbstractString} = EMPTY_CATEGORY_COLOR,
)::CategoricalColors
    if palette isa AbstractString
        continuous_palette = ensure_cached_scale(ValidationContext(["categorical_palette"]), palette)
    else
        continuous_palette = palette
    end
    return categorical_palette_of_set(values isa AbstractSet ? values : Set(values), continuous_palette, empty_color)
end

# The categorical palette of the set of `values`, in the continuous `palette` (see `categorical_palette`).
function categorical_palette_of_set(
    values::AbstractSet{K},
    palette::ContinuousColors,
    empty_color::Maybe{AbstractString},
)::CategoricalColors where {K <: AbstractString}
    sorted_values = sort!(collect(values))
    # The empty value sorts first.
    empty_value = !isempty(sorted_values) && isempty(sorted_values[1]) ? popfirst!(sorted_values) : nothing
    if empty_value !== nothing && empty_color === nothing
        throw(ArgumentError("empty value for categorical_palette without an empty_color"))
    end

    scale = 1 / length(sorted_values)
    color_pairs = Pair{K, String}[
        value => interpolate_color(palette, index * scale) for (index, value) in enumerate(sorted_values)
    ]
    if empty_value !== nothing
        push!(color_pairs, empty_value => String(empty_color::AbstractString))
    end
    return OrderedDict(color_pairs)
end

# The color of a `value` (from 0 to 1) in a continuous `palette`, blended in the XYZ color space.
function interpolate_color(palette::ContinuousColors, value::Real)::AbstractString
    low_color, high_color, fraction = palette_segment(palette, value)
    low_xyz = parse(XYZ, low_color)
    high_xyz = parse(XYZ, high_color)
    interpolated_xyz = low_xyz * (1 - fraction) + high_xyz * fraction
    return "#$(hex(interpolated_xyz))"
end

# The entries of a continuous `palette` around a `value` (from 0 to 1): the color of the entry at or below it, the color
# of the entry at or above it, and the fraction of the way from the first to the second. At an entry, both colors are
# its color, and the fraction is 0.
function palette_segment(palette::ContinuousColors, value::Real)::Tuple{String, String, Float64}
    @assert 0 <= value <= 1
    high_index = searchsortedfirst(palette, value; by = first)
    high_value, high_color = palette[high_index]
    if high_value == value
        return (String(high_color), String(high_color), 0.0)
    else
        low_value, low_color = palette[high_index - 1]
        @assert low_value < value < high_value
        return (String(low_color), String(high_color), (value - low_value) / (high_value - low_value))
    end
end

# Whether a scale configuration is left at its defaults.
function is_default_scale(scale_configuration::ScaleConfiguration)::Bool
    return scale_configuration.minimum === nothing &&
           scale_configuration.maximum === nothing &&
           scale_configuration.include_hidden &&
           scale_configuration.log_base === nothing &&
           scale_configuration.log_regularization == 0 &&
           !scale_configuration.percent
end

# What a graph draws of one of its axes. Each fact holds unless the reason it doesn't is given: whether the axis has a
# title, whether it has ticks, whether it is numeric (has a scale and a grid), and whether it is positioned.
@kwdef struct AxisFacts
    no_title_reason::Maybe{String} = nothing
    no_ticks_reason::Maybe{String} = nothing
    not_numeric_reason::Maybe{String} = nothing
    not_positioned_reason::Maybe{String} = nothing
end

const NOT_POSITIONED_REASON = "for an axis which isn't positioned"

# The facts of the axis at the `axis_field` of a graph's `configuration`. Every fact holds unless the kind of graph says
# otherwise.
Base.@nospecializeinfer function axis_facts(
    @nospecialize(_configuration::AbstractGraphConfiguration),  # NOLINT
    ::Symbol,
)::AxisFacts
    return AxisFacts()
end

# The paths of the leaf fields of a type, in declaration order. The fields of a field of a validated type are leaves
# under its path. This only runs when the package is precompiled, to compute `AXIS_FIELD_PATHS`.
function leaf_field_paths(type::Type)::Vector{String}  # NOT COMPILED
    paths = String[]
    for (field, field_type) in zip(fieldnames(type), fieldtypes(type))
        if field_type <: Validated
            append!(paths, String["$(field).$(path)" for path in leaf_field_paths(field_type)])
        else
            push!(paths, String(field))
        end
    end
    return paths
end

const AXIS_FIELD_PATHS = leaf_field_paths(AxisConfiguration)

# The value of the field at the dotted `path` in a `value`.
Base.@nospecializeinfer function field_value(@nospecialize(value::Any), path::AbstractString)::Any
    for field in split(path, ".")
        value = getfield(value, Symbol(field))
    end
    return value
end

# Whether the `left` and `right` values of a field are equal. A function barrier for their types. Julia's system image
# holds `isequal` of two `Bool` or two `Int` values only inferred. A package's cache can't add native code to it, so a
# dynamic call of it would compile it in each session (see `dict_value`).
function are_equal_field_values(left::Any, right::Any)::Bool
    return isequal(left, right)
end

# The first of the `reasons` which is given (not `nothing`).
function first_reason(reasons::Maybe{String}...)::Maybe{String}
    for reason in reasons
        if reason !== nothing
            return reason
        end
    end
    return nothing
end

"""
    is_specified_field(configuration::AbstractGraphConfiguration; path::AbstractString)::Bool

Whether the field at the `path` (e.g., `"density_axis.ticks_font.size"`) of a graph's `configuration` is specified.
That is, whether it differs from the same field of the default configuration of the same kind of graph.
"""
Base.@nospecializeinfer function is_specified_field(
    @nospecialize(configuration::AbstractGraphConfiguration);
    path::AbstractString,
)::Bool
    return !are_equal_field_values(field_value(configuration, path), field_value(typeof(configuration)(), path))
end

"""
    is_relevant_field(configuration::AbstractGraphConfiguration; path::AbstractString)::Bool

Whether the graph draws the field at the `path` (e.g., `"density_axis.ticks_font.size"`) of its `configuration`.
Specifying a field which isn't relevant is an error. Only the leaf fields of the axes are checked; any other field is
relevant.

Each kind of graph says, for each of its axes, whether it has a title, whether it has ticks, whether it is numeric, and
whether it is positioned. The `scale` fields are relevant for a numeric axis. So are its `show_grid`, and its
`grid_color` if the `show_grid` is set. The `show_ticks` is relevant for an axis with ticks. If it is set, so are the
`ticks_angle` and the `ticks_font`, and the `scale.ticks_digits` of a numeric axis. The `position` and `position_value`
are relevant for a positioned axis. The `title` and `title_font` are relevant for an axis with a title.
"""
Base.@nospecializeinfer function is_relevant_field(
    @nospecialize(configuration::AbstractGraphConfiguration);
    path::AbstractString,
)::Bool
    return irrelevant_field_reason(configuration, path) === nothing
end

# Why the graph doesn't draw the field at the `path` of its `configuration` (see `is_relevant_field`), or `nothing` if
# it does.
Base.@nospecializeinfer function irrelevant_field_reason(
    @nospecialize(configuration::AbstractGraphConfiguration),
    path::AbstractString,
)::Maybe{String}
    parts = split(path, "."; limit = 2)
    axis_field = Symbol(parts[1])
    if length(parts) < 2 ||
       !hasfield(typeof(configuration), axis_field) ||
       fieldtype(typeof(configuration), axis_field) != AxisConfiguration
        return nothing
    end
    axis_path = parts[2]
    axis_configuration = getfield(configuration, axis_field)::AxisConfiguration

    facts = axis_facts(configuration, axis_field)
    hidden_ticks_reason =
        axis_configuration.show_ticks ? nothing : "for graph.configuration.$(axis_field).show_ticks: false"
    hidden_grid_reason =
        axis_configuration.show_grid ? nothing : "for graph.configuration.$(axis_field).show_grid: false"

    if axis_path == "scale.ticks_digits"
        return first_reason(facts.no_ticks_reason, hidden_ticks_reason, facts.not_numeric_reason)
    elseif startswith(axis_path, "scale.")
        return facts.not_numeric_reason
    elseif axis_path in ("position", "position_value")
        return facts.not_positioned_reason
    elseif axis_path == "show_ticks"
        return facts.no_ticks_reason
    elseif axis_path == "ticks_angle" || startswith(axis_path, "ticks_font.")
        return first_reason(facts.no_ticks_reason, hidden_ticks_reason)
    elseif axis_path == "show_grid"
        return facts.not_numeric_reason
    elseif axis_path == "grid_color"
        return first_reason(facts.not_numeric_reason, hidden_grid_reason)
    elseif axis_path == "title" || startswith(axis_path, "title_font.")
        return facts.no_title_reason
    else
        throw(ArgumentError("not a leaf field of an axis: $(path)"))
    end
end

# Validate that each specified field of the axis at the `axis_field` of a graph's `configuration` is relevant (see
# `is_relevant_field`), in the order of the fields. This is done after the rules of the axis's values.
function validate_axis_fields(  # NOFLOSS
    context::ValidationContext,
    configuration::AbstractGraphConfiguration,
    axis_field::AbstractString,
)::Nothing
    default_configuration = typeof(configuration)()
    for axis_path in AXIS_FIELD_PATHS
        path = "$(axis_field).$(axis_path)"
        if !are_equal_field_values(field_value(configuration, path), field_value(default_configuration, path))
            reason = irrelevant_field_reason(configuration, path)
            if reason !== nothing
                throw(ArgumentError("no effect for specified $(location(context)).$(path)\n$(reason)"))
            end
        end
    end
    return nothing
end

# The hand-written `LegendConfiguration`, which the layout reads. See the generated one.
@kwdef mutable struct LegendConfiguration <: Validated
    show::Bool = false
    width::Maybe{Int} = nothing
    height::Maybe{Float32} = nothing
    column::Maybe{Int} = nothing
    order::Maybe{Float32} = nothing
    font::FontConfiguration = FontConfiguration(; size = 12)
    title_font::FontConfiguration = FontConfiguration(; size = 14, is_bold = true)
end

function visit_graph_parts(visitor::Function, part::LegendConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_leaf(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, legend_configuration::LegendConfiguration)::Nothing
    for (field, value) in (
        ("width", legend_configuration.width),
        ("height", legend_configuration.height),
        ("column", legend_configuration.column),
        ("order", legend_configuration.order),
    )
        if value !== nothing && !legend_configuration.show
            throw(ArgumentError("can't specify $(location(context)).$(field) w/o $(location(context)).show"))
        end
    end

    default_legend_configuration = LegendConfiguration()
    for (field, font_configuration, default_configuration) in (
        ("font", legend_configuration.font, default_legend_configuration.font),
        ("title_font", legend_configuration.title_font, default_legend_configuration.title_font),
    )
        if !is_default_font(font_configuration, default_configuration) && !legend_configuration.show
            throw(ArgumentError("can't specify $(location(context)).$(field) w/o $(location(context)).show"))
        end
        validate_field(context, field, font_configuration)
    end

    if legend_configuration.width !== nothing
        validate_in(context, "width") do
            validate_is_above(context, legend_configuration.width, 0)
            return nothing
        end
    end

    if legend_configuration.height !== nothing
        validate_in(context, "height") do
            validate_is_finite(context, legend_configuration.height)
            validate_is_above(context, legend_configuration.height, 0)
            validate_is_at_most(context, legend_configuration.height, 1)
            return nothing
        end
    end

    if legend_configuration.column !== nothing
        validate_in(context, "column") do
            validate_is_at_least(context, legend_configuration.column, 1)
            return nothing
        end
    end

    if legend_configuration.order !== nothing
        validate_in(context, "order") do
            validate_is_finite(context, legend_configuration.order)
            return nothing
        end
    end

    return nothing
end

# The hand-written `SizesConfiguration`, which the layout reads. See the generated one.
@kwdef mutable struct SizesConfiguration <: Validated
    fixed::Maybe{Float32} = nothing
    scale::ScaleConfiguration = ScaleConfiguration()
    smallest::Float32 = 6
    span::Float32 = 12
    legend::LegendConfiguration = LegendConfiguration()
    title::Maybe{String} = nothing
end

function visit_graph_parts(visitor::Function, part::SizesConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_leaf(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, sizes_configuration::SizesConfiguration)::Nothing
    validate_field(context, "scale", sizes_configuration.scale)
    validate_field(context, "legend", sizes_configuration.legend)

    if sizes_configuration.scale.percent
        throw(ArgumentError("unsupported $(location(context)).scale.percent\n" * "(sizes are not shown as percents)"))
    end

    if sizes_configuration.scale.ticks_digits !== nothing
        throw(
            ArgumentError("unsupported $(location(context)).scale.ticks_digits\n" * "(sizes are shown without ticks)"),
        )
    end

    if sizes_configuration.fixed !== nothing
        validate_in(context, "fixed") do
            validate_is_finite(context, sizes_configuration.fixed)
            return validate_is_above(context, sizes_configuration.fixed, 0)
        end

        if !is_default_scale(sizes_configuration.scale)
            throw(ArgumentError("can't specify both $(location(context)).fixed\n" * "and $(location(context)).scale"))
        end

        if sizes_configuration.legend.show
            throw(
                ArgumentError(
                    "can't specify both $(location(context)).fixed\n" * "and $(location(context)).legend.show",
                ),
            )
        end

        return nothing
    else
        validate_in(context, "smallest") do
            validate_is_finite(context, sizes_configuration.smallest)
            validate_is_above(context, sizes_configuration.smallest, 0)
            return nothing
        end

        validate_in(context, "span") do
            validate_is_finite(context, sizes_configuration.span)
            validate_is_above(context, sizes_configuration.span, 0)
            return nothing
        end
    end

    return nothing
end

# The hand-written `ColorsConfiguration`, which the layout reads. See the generated one.
@kwdef mutable struct ColorsConfiguration <: Validated
    palette::Maybe{Union{String, ContinuousColors, CategoricalColors, AutomaticColors}} = nothing
    fixed::Maybe{String} = nothing
    scale::ScaleConfiguration = ScaleConfiguration()
    legend::LegendConfiguration = LegendConfiguration()
    title::Maybe{String} = nothing
end

function visit_graph_parts(visitor::Function, part::ColorsConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_leaf(visitor, part, visited)
    return nothing
end

function Validations.validate(
    context::ValidationContext,
    colors_configuration::ColorsConfiguration,
)::Maybe{AbstractString}
    validate_field(context, "scale", colors_configuration.scale)
    validate_field(context, "legend", colors_configuration.legend)

    palette = colors_configuration.palette

    if colors_configuration.fixed !== nothing
        if palette !== nothing
            throw(ArgumentError("can't specify both $(location(context)).fixed\n" * "and $(location(context)).palette"))
        end

        if colors_configuration.scale.minimum !== nothing ||
           colors_configuration.scale.maximum !== nothing ||
           colors_configuration.scale.log_base !== nothing ||
           colors_configuration.scale.percent
            throw(
                ArgumentError(
                    "can't specify both $(location(context)).fixed\n" *
                    "and any of $(location(context)).scale.(minimum,maximum,log_base,percent)",
                ),
            )
        end

        if colors_configuration.legend.show
            throw(
                ArgumentError(
                    "can't specify both $(location(context)).fixed\n" * "and $(location(context)).legend.show",
                ),
            )
        end

        validate_in(context, "fixed") do
            validate_is_color(context, colors_configuration.fixed)
            return nothing
        end
    end

    if palette === nothing
        return nothing
    end

    if palette isa AbstractString
        ensure_cached_scale(context, palette)
        return nothing
    end

    if palette isa ContinuousColors
        validate_vector_is_not_empty(context, "palette", palette)

        values = palette_values(fieldtype(eltype(palette), 1), palette)  # NOLINT
        for (index, (low_value, high_value)) in enumerate(zip(values[1:(end - 1)], values[2:end]))
            if low_value > high_value
                throw(
                    ArgumentError(
                        "palette value $(location(context)).palette[$(index)].value: $(low_value)\n" *
                        "is above value $(location(context)).palette[$(index + 1)].value: $(high_value)",
                    ),
                )
            end
        end

        validate_vector_entries(context, "palette", palette) do _, (_, color)
            validate_in(context, "color") do
                validate_is_color(context, color)
                return nothing
            end
        end

        validate_is_range(context, "palette[1].value", palette[1][1], "palette[end].value", palette[end][1])

        if colors_configuration.scale.log_base !== nothing
            validate_in(context, "(palette[1].value + scale.log_regularization)") do
                validate_is_above(context, palette[1][1] + colors_configuration.scale.log_regularization, 0)
                return nothing
            end
        end

        return nothing
    end

    if palette isa CategoricalColors
        palette_dict = categorical_colors_dict(palette)

        validate_dict_is_not_empty(context, "palette", palette_dict)

        validate_dict_entries(context, "palette", palette_dict) do _, color
            validate_in(context, "color") do
                validate_is_color(context, color)
                return nothing
            end
        end

        if colors_configuration.scale.minimum !== nothing ||
           colors_configuration.scale.maximum !== nothing ||
           colors_configuration.scale.log_base !== nothing ||
           colors_configuration.scale.percent
            throw(
                ArgumentError(
                    "can't specify both categorical $(location(context)).palette\n" *
                    "and any of $(location(context)).scale.(minimum,maximum,log_base,percent)",
                ),
            )
        end

        return nothing
    end

    if palette isa AutomaticColors
        empty_color = palette.empty_color
        if empty_color !== nothing
            validate_in(context, "palette.empty_color") do
                validate_is_color(context, empty_color)
                return nothing
            end
        end
        return nothing
    end

    @assert false
end

# The value of each entry of the `palette`, as a vector of `T`.
function palette_values(::Type{T}, palette::ContinuousColors)::Vector{T} where {T <: Real}
    return T[entry[1] for entry in palette]
end

# The hand-written `Stacking`, which the layout reads. See the generated one.
@enum Stacking StackValues StackFractions

# The hand-written `VectorValuesData`, which the layout reads. See the generated one.
@kwdef mutable struct VectorValuesData
    vector::Maybe{Union{AbstractVector{<:Real}, AbstractVector{<:AbstractString}}} = nothing
    title::Maybe{String} = nothing
end

function visit_graph_parts(visitor::Function, part::VectorValuesData, visited::Base.IdSet)::Nothing
    visit_graph_leaf(visitor, part, visited)
    return nothing
end

# How to show each value as hover text, in Julia and in a browser. The `julia` function takes a value and returns its
# text. The `javascript` source is an expression whose value is a JavaScript function giving the same text for the same
# value; it may use the functions of `NUMBER_TEXTS_JAVASCRIPT`. A hover built in Julia uses the `julia` function, and a
# hover built in a browser uses the `javascript` one.
#
# The `plotly` template is a fallback, for a browser which doesn't run our code. It is a Plotly hover template of the
# value as Plotly holds it, written with the variable `value` (e.g., `%{value:.2f}`). Plotly holds the scaled value:
# `100` times the value for a percent scale, and its exponent for a log scale. So the template matches the value only if
# the format matches its scale (e.g., a percent format for a percent scale). Its numbers are formatted by Plotly, so
# they may differ a little from the `julia` and `javascript` text.
#
# A `HoverFormat` is callable: `hover_format(value)` is `hover_format.julia(value)`. `some_graphs_hover_format` builds
# all three from a hover format of the schema.
struct HoverFormat
    julia::Function
    javascript::String
    plotly::String
end

function (hover_format::HoverFormat)(value::Any)::String
    return hover_format.julia(value)
end

# The JavaScript source of a hover format whose text of a `value` is the `body` expression, with the functions of
# `NUMBER_TEXTS_JAVASCRIPT` in scope.
function number_texts_javascript(body::AbstractString)::String
    return "(() => {\n$(NUMBER_TEXTS_JAVASCRIPT)\nreturn (value) => $(body);\n})()"
end

# The JavaScript literal of a keyword's value: `null` if it isn't given.
function javascript_literal(value::Maybe{Integer})::String
    return value === nothing ? "null" : string(value)
end

# The Plotly template of a value with a fixed number of `digits` after the decimal point, or with `sigdigits`
# significant digits.
function plotly_number_template(digits::Maybe{Integer}, sigdigits::Maybe{Integer})::String
    if digits !== nothing
        return "%{value:.$(digits)f}"
    else
        return "%{value:.$(sigdigits)g}"
    end
end

"""
    number_format(;
        digits::Maybe{Integer} = nothing,
        sigdigits::Maybe{Integer} = nothing,
        separated::Bool = true,
    )::NumberFormat

A [`NumberFormat`](@ref SomeGraphs.SomeGraphsSchema.NumberFormat) showing each value as its [`number_text`](@ref) with
these keywords. Exactly one of `digits` and `sigdigits` must be given, as in `round`. A fixed number of `digits` suits a
linear scale, and `sigdigits` suits a log scale. If `separated`, the digits are grouped by 3. The same holds for the
other formats.
"""
function number_format(;
    digits::Maybe{Integer} = nothing,
    sigdigits::Maybe{Integer} = nothing,
    separated::Bool = true,
)::SomeGraphsSchema.NumberFormat
    @assert (digits === nothing) != (sigdigits === nothing)
    return SomeGraphsSchema.NumberFormat(; digits, sigdigits, separated)
end

"""
    scientific_format(; digits::Integer, separated::Bool = true)::ScientificFormat

A [`ScientificFormat`](@ref SomeGraphs.SomeGraphsSchema.ScientificFormat) showing each value as its
[`scientific_text`](@ref) with these keywords (e.g., `1.23e-02` for `0.012345` with 2 digits).
"""
function scientific_format(; digits::Integer, separated::Bool = true)::SomeGraphsSchema.ScientificFormat
    @assert digits >= 0
    return SomeGraphsSchema.ScientificFormat(; digits, separated)
end

"""
    percent_format(;
        digits::Maybe{Integer} = nothing,
        sigdigits::Maybe{Integer} = nothing,
        separated::Bool = true,
    )::PercentFormat

A [`PercentFormat`](@ref SomeGraphs.SomeGraphsSchema.PercentFormat) showing each value (a fraction) as its
[`percent_text`](@ref) with these keywords (e.g., `25.0%` for `0.25` with 1 digit, or `0.123%` for `0.00123` with 3
significant digits). This matches an axis whose `scale.percent` is set.
"""
function percent_format(;
    digits::Maybe{Integer} = nothing,
    sigdigits::Maybe{Integer} = nothing,
    separated::Bool = true,
)::SomeGraphsSchema.PercentFormat
    @assert (digits === nothing) != (sigdigits === nothing)
    return SomeGraphsSchema.PercentFormat(; digits, sigdigits, separated)
end

"""
    log_hover_format(
        hover_format::BaseHoverFormat;
        log_base::Maybe{LogBase},
        percent::Bool = false,
    )::HoverFormat

A [`LogFormat`](@ref SomeGraphs.SomeGraphsSchema.LogFormat) showing each value by the `hover_format`, followed by its
exponent in the `log_base`, marked as the ticks of a `Log2Base` axis are (e.g., `4.00 (\u20822.00)` for `4`, with a
`Log2Base`). This matches an axis or a color scale with this `log_base`. If `percent`, the exponent is of the percent
(`100` times the value), as for an axis whose `scale.percent` is set. The exponent has 2 digits after the decimal point.
A value which isn't positive has no exponent. Without a `log_base`, this is just the `hover_format`.
"""
function log_hover_format(
    hover_format::SomeGraphsSchema.BaseHoverFormat;
    log_base::Maybe{SomeGraphsSchema.LogBase},
    percent::Bool = false,
)::SomeGraphsSchema.HoverFormat
    if log_base === nothing
        return hover_format
    else
        return SomeGraphsSchema.LogFormat(; format = hover_format, log_base, percent)
    end
end

# The hover format of this package which a hover format of the schema stands for.
function some_graphs_hover_format(format::SomeGraphsSchema.NumberFormat)::HoverFormat
    digits = format.digits
    sigdigits = format.sigdigits
    separated = format.separated
    return HoverFormat(
        value -> number_text(value; digits, sigdigits, separated),
        number_texts_javascript(
            "number_text(value, $(javascript_literal(digits)), $(javascript_literal(sigdigits)), $(separated))",
        ),
        plotly_number_template(digits, sigdigits),
    )
end

function some_graphs_hover_format(format::SomeGraphsSchema.ScientificFormat)::HoverFormat
    digits = format.digits
    separated = format.separated
    return HoverFormat(
        value -> scientific_text(value; digits, separated),
        number_texts_javascript("scientific_text(value, $(digits), $(separated))"),
        "%{value:.$(digits)e}",
    )
end

function some_graphs_hover_format(format::SomeGraphsSchema.PercentFormat)::HoverFormat
    digits = format.digits
    sigdigits = format.sigdigits
    separated = format.separated
    return HoverFormat(
        value -> percent_text(value; digits, sigdigits, separated),
        number_texts_javascript(
            "percent_text(value, $(javascript_literal(digits)), $(javascript_literal(sigdigits)), $(separated))",
        ),
        plotly_number_template(digits, sigdigits) * "%",
    )
end

# The `plotly` template of a log format is the exponent alone, since that is the value Plotly holds for a log scale.
function some_graphs_hover_format(format::SomeGraphsSchema.LogFormat)::HoverFormat
    hover_format = some_graphs_hover_format(format.format)
    base = format.log_base === SomeGraphsSchema.Log2Base ? 2 : 10
    scale = format.percent ? 100 : 1
    # The exponent is computed in `Float64` as JavaScript computes it, so both give the same text.
    function log_hover(value::Real)::String
        if value <= 0
            return hover_format(value)
        end
        exponent = number_text(log(scale * Float64(value)) / log(base); digits = 2, separated = false)
        return "$(hover_format(value)) (<sub>$(base)</sub>$(exponent))"
    end
    javascript = """
        (() => {
        $(NUMBER_TEXTS_JAVASCRIPT)
        const format = $(hover_format.javascript);
        return (value) => {
          if (value <= 0) {
            return format(value);
          }
          const exponent = number_text(Math.log($(scale) * value) / Math.log($(base)), 2, null, false);
          return `\${format(value)} (<sub>$(base)</sub>\${exponent})`;
        };
        })()"""
    return HoverFormat(log_hover, javascript, "<sub>$(base)</sub>%{value:.2f}")
end

"""
The [`HoverFormat`](@ref SomeGraphs.SomeGraphsSchema.HoverFormat) of a value when no `hover_format` is given: a
[`NumberFormat`](@ref SomeGraphs.SomeGraphsSchema.NumberFormat) with 3 significant digits. It applies to floating point
values. Any other value is shown as it is.
"""
const DEFAULT_HOVER_FORMAT = SomeGraphsSchema.NumberFormat(; sigdigits = 3)

# The hand-written `HoverFormat` of `DEFAULT_HOVER_FORMAT`, which the layout reads. A floating point value has 3
# significant digits, and any other value is as Julia prints it. Its `javascript` and `plotly` halves are those of
# floating point values, since a browser holds every number as one.
const DEFAULT_SOME_GRAPHS_HOVER_FORMAT = let float_format = some_graphs_hover_format(DEFAULT_HOVER_FORMAT)
    HoverFormat(
        value -> value isa AbstractFloat ? float_format(value) : string(value),
        float_format.javascript,
        float_format.plotly,
    )
end

# The values as the strings a hover shows, by the `hover_format` if there is one. Only strings can be a hover, so
# anything else is converted. Converted strings are a dense array even if the values are sparse, since `SparseArrays`
# doesn't support strings (a broadcast would keep the values' sparse type).
function hover_strings(value_per_entry::AbstractArray, hover_format::HoverFormat)::AbstractArray{<:AbstractString}
    return String[hover_format(value) for value in value_per_entry]
end

function hover_strings(value_per_entry::AbstractArray{<:AbstractString}, ::Nothing)::AbstractArray{<:AbstractString}
    return value_per_entry
end

function hover_strings(value_per_entry::AbstractArray{<:Real}, ::Nothing)::AbstractArray{<:AbstractString}
    return String[DEFAULT_SOME_GRAPHS_HOVER_FORMAT(value) for value in value_per_entry]
end

# The hand-written `VectorHoverValues`, which the layout reads. See the generated one.
@kwdef struct VectorHoverValues
    values::AbstractVector
    title::Maybe{String} = nothing
    hover_format::Maybe{HoverFormat} = nothing
end

# The hand-written `VectorHoverLine`, which the layout reads. See the generated one.
const VectorHoverLine = Union{AbstractVector{<:AbstractString}, VectorHoverValues}

# The hand-written `MatrixHoverValues`, which the layout reads. See the generated one.
@kwdef struct MatrixHoverValues
    values::AbstractMatrix
    title::Maybe{String} = nothing
    hover_format::Maybe{HoverFormat} = nothing
end

# The hand-written `MatrixHoverLine`, which the layout reads. See the generated one.
const MatrixHoverLine = Union{AbstractMatrix{<:AbstractString}, MatrixHoverValues}

# The array of the entries of a hover `line`: the texts, or the values to show as text.
function hover_line_entries(line::AbstractArray{<:AbstractString})::AbstractArray
    return line
end

function hover_line_entries(line::Union{VectorHoverValues, MatrixHoverValues})::AbstractArray
    return line.values
end

# The text of each entry of a hover `line`.
function hover_line_texts(line::AbstractArray{<:AbstractString})::AbstractArray{<:AbstractString}
    return line
end

function hover_line_texts(line::Union{VectorHoverValues, MatrixHoverValues})::AbstractArray{<:AbstractString}
    texts = hover_strings(line.values, line.hover_format)
    if line.title !== nothing
        texts = "$(line.title): " .* texts
    end
    return texts
end

# The hover text of each entry: its `hover_lines` joined by `<br>`, in their order, or `nothing` if there are none. A
# line which the hover of an entry already has is not added again (e.g. when the same property both annotates and groups
# the entities).
function hover_lines_texts(hover_lines::AbstractVector{<:VectorHoverLine})::Maybe{Vector{String}}
    joined_texts = nothing
    for line in hover_lines
        joined_texts = Core.invokelatest(joined_hover_texts, joined_texts, hover_line_texts(line))::Vector{String}
    end
    return joined_texts
end

function hover_lines_texts(hover_lines::AbstractVector{<:MatrixHoverLine})::Maybe{Matrix{String}}
    joined_texts = nothing
    for line in hover_lines
        joined_texts = Core.invokelatest(joined_hover_texts, joined_texts, hover_line_texts(line))::Matrix{String}
    end
    return joined_texts
end

# The hover text of each entry with the `texts` of one more line added below the `joined_texts` of the lines before it,
# unless the entry already has that line.
function joined_hover_texts(::Nothing, texts::AbstractArray{<:AbstractString, N})::Array{String, N} where {N}
    return convert(Array{String, N}, texts)
end

function joined_hover_texts(
    joined_texts::Array{String, N},
    texts::AbstractArray{<:AbstractString, N},
)::Array{String, N} where {N}
    @assert size(texts) == size(joined_texts)
    next_joined_texts = Array{String, N}(undef, size(texts))
    for index in LinearIndices(texts)
        joined_text = joined_texts[index]
        text = texts[index]
        if text in split(joined_text, "<br>")
            next_joined_texts[index] = joined_text
        else
            next_joined_texts[index] = joined_text * "<br>" * text
        end
    end
    return next_joined_texts
end

# Validate that each of the `hover_lines` of a `field` of a graph has an entry per entity, as per the `base` field.
function validate_hover_lines_length(
    context::ValidationContext,
    field::AbstractString,
    hover_lines::AbstractVector{<:VectorHoverLine},
    base::AbstractString,
    n_entities::Integer,
)::Nothing
    for (index, line) in enumerate(hover_lines)
        validate_vector_length(context, "$(field).hover_lines[$(index)]", hover_line_entries(line), base, n_entities)
    end
    return nothing
end

# Validate that each of the `hover_lines` of a `field` of a graph has an entry per cell, as per the `base` field.
function validate_hover_lines_size(
    context::ValidationContext,
    field::AbstractString,
    hover_lines::AbstractVector{<:MatrixHoverLine},
    base::AbstractString,
    expected_size::Tuple{Integer, Integer},
)::Nothing
    for (index, line) in enumerate(hover_lines)
        validate_matrix_size(context, "$(field).hover_lines[$(index)]", hover_line_entries(line), base, expected_size)
    end
    return nothing
end

# Validate that at least one of the `parts` of a `field` of a graph (series, distributions, lines) `is_shown`.
function validate_some_are_shown(context::ValidationContext, field::AbstractString, parts::AbstractVector)::Nothing
    if !any(part.is_shown for part in parts)
        throw(ArgumentError("no is_shown $(location(context)).$(field)"))
    end
    return nothing
end

# The hand-written `VectorEntitiesData`, which the layout reads. See the generated one.
@kwdef mutable struct VectorEntitiesData
    names::Maybe{AbstractVector{<:AbstractString}} = nothing
    hover_lines::Vector{VectorHoverLine} = VectorHoverLine[]
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}} = nothing
    order::Maybe{AbstractVector{<:Integer}} = nothing
end

function visit_graph_parts(visitor::Function, part::VectorEntitiesData, visited::Base.IdSet)::Nothing
    visit_graph_leaf(visitor, part, visited)
    return nothing
end

# Validate the `order` of the `entities` of a `field` of a graph, which has `n_entities` entities as per the `base`
# field. It is validated where the graph lays these entities out by it (`is_ordered`), and rejected where the graph
# would ignore it.
function validate_entities_order(
    context::ValidationContext,
    field::AbstractString,
    entities::VectorEntitiesData,
    base::AbstractString,
    n_entities::Integer;
    is_ordered::Bool,
)::Nothing
    if is_ordered
        validate_vector_length(context, "$(field).order", entities.order, base, n_entities)
    elseif entities.order !== nothing
        throw(ArgumentError("no effect for specified $(location(context)).$(field).order"))
    end
    return nothing
end

# The hand-written `ArrangementData`, which the layout reads. See the generated one.
@kwdef mutable struct ArrangementData
    hclust::Maybe{Hclust} = nothing
    groups::VectorValuesData = VectorValuesData()
    subgroups::VectorValuesData = VectorValuesData()
    order_by::VectorValuesData = VectorValuesData()
    arrange_by::Maybe{AbstractMatrix{<:Real}} = nothing
end

function visit_graph_parts(visitor::Function, part::ArrangementData, visited::Base.IdSet)::Nothing
    visit_graph_leaf(visitor, part, visited)
    return nothing
end

# The hand-written `SidePlacement`, which the layout reads. See the generated one.
struct SidePlacement
    order::AbstractVector{<:Integer}
    hclust::Maybe{Hclust}
end

function visit_graph_parts(visitor::Function, part::SidePlacement, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

# The hand-written `MatrixValuesData`, which the layout reads. See the generated one.
@kwdef mutable struct MatrixValuesData
    matrix::Maybe{AbstractMatrix{<:Real}} = nothing
    title::Maybe{String} = nothing
end

function visit_graph_parts(visitor::Function, part::MatrixValuesData, visited::Base.IdSet)::Nothing
    visit_graph_leaf(visitor, part, visited)
    return nothing
end

function MatrixValuesData(matrix::AbstractMatrix{<:Real})::MatrixValuesData
    return MatrixValuesData(; matrix)
end

# The hand-written `MatrixEntitiesData`, which the layout reads. See the generated one.
@kwdef mutable struct MatrixEntitiesData
    hover_lines::Vector{MatrixHoverLine} = MatrixHoverLine[]
end

function visit_graph_parts(visitor::Function, part::MatrixEntitiesData, visited::Base.IdSet)::Nothing
    visit_graph_leaf(visitor, part, visited)
    return nothing
end

# The hand-written `AnnotationData`, which the layout reads. See the generated one.
@kwdef mutable struct AnnotationData <: Validated
    values::VectorValuesData = VectorValuesData()
    colors::ColorsConfiguration = ColorsConfiguration()
    is_shown::Bool = true
end

function visit_graph_parts(visitor::Function, part::AnnotationData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(
    context::ValidationContext,
    annotation_data::AnnotationData,
    expected_base::AbstractString,
    expected_length::Integer,
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}},
)::Nothing
    validate_field(context, "colors", annotation_data.colors)

    if annotation_data.colors.fixed !== nothing
        throw(ArgumentError("can't specify $(location(context)).colors.fixed"))
    end

    values = annotation_data.values.vector
    if values === nothing
        throw(ArgumentError("must specify $(location(context)).values.vector"))
    end

    validate_vector_length(context, "values.vector", values, expected_base, expected_length)
    validate_vector_is_finite(context, "values.vector", values)

    # With no palette, the annotation's string values are used as explicit color names; validate them (an invalid color
    # name would otherwise be silently rendered black by Plotly).
    palette = annotation_data.colors.palette
    if palette === nothing && values isa AbstractVector{<:AbstractString}
        validate_vector_entries(context, "values.vector", values) do _, color
            validate_is_color(context, color)
            return nothing
        end
    elseif palette isa AutomaticColors && palette.empty_color === nothing && values isa AbstractVector{<:AbstractString}
        annotation_location = location(context)
        validate_vector_entries(context, "values.vector", values, mask) do _, value
            if isempty(value)
                throw(
                    ArgumentError(
                        "empty $(location(context))\nfor $(annotation_location).colors.palette.empty_color: nothing",
                    ),
                )
            end
        end
    end

    return nothing
end

# The hand-written `AnnotationSize`, which the layout reads. See the generated one.
@kwdef mutable struct AnnotationSize <: Validated
    size::Int = 16
    gap::Int = 2
end

function visit_graph_parts(visitor::Function, part::AnnotationSize, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, annotation_size::AnnotationSize)::Nothing
    validate_in(context, "size") do
        return validate_is_above(context, annotation_size.size, 0)
    end

    validate_in(context, "gap") do
        return validate_is_at_least(context, annotation_size.gap, 0)
    end

    return nothing
end

# The hand-written `SubGraphsConfiguration`, which the layout reads. See the generated one.
@kwdef mutable struct SubGraphsConfiguration <: Validated
    separate::Bool = false
    gap::Int = 10
    minimal_size::Int = 10
end

function visit_graph_parts(visitor::Function, part::SubGraphsConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, sub_graphs_configuration::SubGraphsConfiguration)::Nothing
    for (field, value) in
        (("gap", sub_graphs_configuration.gap), ("minimal_size", sub_graphs_configuration.minimal_size))
        if value != 10 && !sub_graphs_configuration.separate
            throw(ArgumentError("can't specify $(location(context)).$(field) w/o $(location(context)).separate"))
        end
    end

    validate_in(context, "gap") do
        return validate_is_at_least(context, sub_graphs_configuration.gap, 0)
    end

    validate_in(context, "minimal_size") do
        return validate_is_at_least(context, sub_graphs_configuration.minimal_size, 0)
    end

    return nothing
end

# The gap between separate sub-graphs, or `nothing` if they aren't separate.
function sub_graphs_gap(sub_graphs_configuration::SubGraphsConfiguration)::Maybe{Integer}
    return sub_graphs_configuration.separate ? sub_graphs_configuration.gap : nothing
end

end  # module
