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
export CategoricalColors
export ColorsConfiguration
export ContinuousColors
export DashDotLine
export DashLine
export DotLine
export Drawing
export Drawings
export EMPTY_CATEGORY_COLOR
export EdgePosition
export FigureConfiguration
export FigureKind
export FontConfiguration
export GenericRange
export GenericSize
export Graph
export GraphFigure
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
export MatrixTitledData
export MaybePixelSize
export MaybeRange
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
export VectorOnlyData
export VectorTitledData
export VerticalValues
export ZeroPosition
export categorical_palette
export clone_graph_sharing_data
export compile_graph
export default_draw_seconds_per_entry
export default_figure_directory
export default_figure_format
export figure_to_json
export flip_graph_axes
export flip_graph_axes!
export graph_to_figure
export graph_to_html
export graph_to_image
export graph_to_json
export graph_to_wire
export is_relevant_field
export is_specified_field
export log_hover_format
export number_format
export percent_format
export render_graph
export save_graph
export scientific_format
export set_figure_defaults
export show_graph
export validate_graph

using Base.Multimedia
using NamedArrays
using OrderedCollections
using PlotlyBase

using ..NumberTexts
using ..Validations
using Colors
using ColorVectorSpace

import Base.ScopedValues.ScopedValue
import Base.ScopedValues.with
import Clustering.Hclust
import JSON
import TanayLabUtilities

import ..NumberTexts.validate_text_digits
import ..SomeGraphsSchema
import ..SomeGraphsSchema.DEFAULT_BASE_PATHS
import ..SomeGraphsSchema.DrawingFormat
import ..SomeGraphsSchema.FILE_SUFFIXES
import ..SomeGraphsSchema.HtmlFormat
import ..SomeGraphsSchema.PdfFormat
import ..SomeGraphsSchema.PngFormat
import ..SomeGraphsSchema.StandaloneHtmlFormat
import ..SomeGraphsSchema.SvgFormat
import ..SomeGraphsSchema.visit_graph_parts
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

# A graph of SomeGraphs.jl's structs, or of the schema's structs.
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
# of a role, such as an `AxisConfiguration` or a `VectorTitledData`, which a visitor handles whole (e.g. together with
# its scale). The generated `visit_graph_parts(visitor, target)` starts a walk with an empty set.
#
# Each struct of this package which a graph or a view may hold has a method of its own, defined right after it. A leaf's
# method calls `visit_graph_leaf`. Any other struct's method calls `visit_graph_fields`, which also walks its fields, so
# a new field is walked without further code. There is no fallback, so a walk which reaches a struct without a method is
# an error.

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
    SomeGraphsSchema.VectorTitledData,
    SomeGraphsSchema.VectorOnlyData,
    SomeGraphsSchema.VectorEntitiesData,
    SomeGraphsSchema.ArrangementData,
    SomeGraphsSchema.MatrixTitledData,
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

# The page of a `graph` (see `graph_to_html`), and its page for a notebook if it `is_shown` there, or `nothing`. The
# page for a notebook holds the notebook part of SomeGraphs.js.
function graph_pages end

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

"""
    graph_to_wire(graph::Graph)::Tuple{String, Vector{Vector{UInt8}}}

The wire message of a graph, which SomeGraphs reads in any language: its JSON text, and the binary buffers the text
refers to.
"""
function graph_to_wire end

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

# The fields of a `config` which aren't `nothing`, as PlotlyBase lowers it, and four which PlotlyBase's `PlotConfig`
# has no field for. `doubleClick: "reset"`: a double click resets the axes, as the Plotly toolbar's "Reset axes" button
# does, rather than alternate with fitting them to the data. Both reset them to the ranges of the first figure Plotly
# drew in the element, so a host draws a figure with another `uirevision` anew (see `SOME_GRAPHS_SCRIPT`).
# `showSendToCloud: false`: the Plotly toolbar has no "Share chart" button, which would post the figure, data included,
# to Plotly's cloud.
# `showAxisRangeEntryBoxes: false`: a click on an axis end opens no box to type its range in. In JupyterLab, the Enter
# of such a box would also enter the cell's editor.
# `editSelection: false`: a click activates no drawn selection, so the mouse never moves, resizes or deletes one.
function config_fields(config::PlotConfig)::Dict{Symbol, Any}
    fields = Dict{Symbol, Any}(
        :doubleClick => "reset",
        :showSendToCloud => false,
        :showAxisRangeEntryBoxes => false,
        :editSelection => false,
    )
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

# A copy of a `part` of a graph (a hover line, the values of a role, an annotation, the configuration of a side of a
# heatmap, ...) which shares its data values and nothing else, as `clone_graph_sharing_data` copies a graph.
function clone_part_sharing_data(part::T)::T where {T}
    shared_values = IdDict{Any, Any}()
    share_data_values!(shared_values, part)
    return Base.deepcopy_internal(part, shared_values)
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

# A `width` and a `height`, of any type `T`, which the layout uses.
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

# The size of a figure along each dimension which its configuration leaves free, before it grows to fit its content:
# Plotly's default size, or the size which a call of `compile_graph` gives. Only the Julia layout reads it.
const FREE_FIGURE_SIZE = ScopedValue(PixelSize(PLOTLY_DEFAULT_WIDTH, PLOTLY_DEFAULT_HEIGHT))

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

"""
    @kwdef struct GraphFigure
        figure::PlotlyFigure
        sizes::GraphSizes
        graph_kind::String
    end

A graph compiled to a [`PlotlyFigure`](@ref), with the `sizes` it is laid out at (see
[`GraphSizes`](@ref SomeGraphs.SomeGraphsSchema.GraphSizes)). The `graph_kind` is the kind of the compiled graph, as the
wire names it (e.g. `"HeatmapGraph"`). Its JSON text is given by [`figure_to_json`](@ref).
"""
@kwdef struct GraphFigure
    figure::PlotlyFigure
    sizes::SomeGraphsSchema.GraphSizes
    graph_kind::String
end

"""
    @kwdef struct Drawing
        format::DrawingFormat
        content::Union{Vector{UInt8}, String}
        sizes::Maybe{GraphSizes}
        graph_kind::String
    end

A graph drawn in a `DrawingFormat`:

  - `PngFormat` is a PNG image.
  - `SvgFormat` is an SVG image.
  - `PdfFormat` is a PDF document.
  - `HtmlFormat` is a small page, which loads its scripts from the web.
  - `StandaloneHtmlFormat` is a standalone page, which holds its scripts.

The `content` is what a file of the format holds: bytes for a `PngFormat` or a `PdfFormat`, and text for the other
formats. The `sizes` are those of the drawn figure (see [`GraphSizes`](@ref SomeGraphs.SomeGraphsSchema.GraphSizes)).
An HTML page has none, since it lays out the graph at the size it is shown at. The `graph_kind` is the kind of the
drawn graph, as in a [`GraphFigure`](@ref).

A `content` of the wrong type for the `format` is an `ArgumentError`. So are `sizes` for an HTML page, and no `sizes`
for another format.
"""
@kwdef struct Drawing
    format::DrawingFormat
    content::Union{Vector{UInt8}, String}
    sizes::Maybe{SomeGraphsSchema.GraphSizes}
    graph_kind::String
    # The PNG of the graph of an HTML or a PDF drawing rendered in a notebook, which shows where the page or the PDF
    # doesn't.
    _notebook_png::Maybe{Drawing} = nothing
    # The page of an HTML drawing rendered in a notebook, which holds the notebook part of SomeGraphs.js.
    _notebook_page::Maybe{String} = nothing

    function Drawing(
        format::DrawingFormat,
        content::Union{Vector{UInt8}, String},
        sizes::Maybe{SomeGraphsSchema.GraphSizes},
        graph_kind::AbstractString,
        _notebook_png::Maybe{Drawing} = nothing,
        _notebook_page::Maybe{AbstractString} = nothing,
    )
        is_bytes = format == PngFormat || format == PdfFormat
        if is_bytes != (content isa Vector{UInt8})
            throw(ArgumentError("the content of a drawing of $(format) must be $(is_bytes ? "bytes" : "text")"))
        end
        is_html = format == HtmlFormat || format == StandaloneHtmlFormat
        if is_html != (sizes === nothing)
            throw(ArgumentError("a drawing of $(format) must $(is_html ? "have no" : "have") sizes"))
        end
        @assert _notebook_page === nothing || (is_html && _notebook_png !== nothing)
        @assert _notebook_png === nothing ||
                (_notebook_png.format == PngFormat && (format == PdfFormat || _notebook_page !== nothing))
        return new(format, content, sizes, graph_kind, _notebook_png, _notebook_page)
    end
end

"""
    struct Drawings
        vector::Vector{Drawing}
    end

Some [`Drawing`](@ref)s, in order. It is made from any vector or tuple of drawings, and its `vector` holds a copy of
them. A notebook displays the drawings one after another, in one output, when this is the value of a cell. This needs
each HTML or PDF drawing to be rendered in the notebook (see [`show_graph`](@ref)).
"""
struct Drawings
    vector::Vector{Drawing}

    function Drawings(drawings::Union{AbstractVector{<:Drawing}, Tuple{Vararg{Drawing}}})
        return new(collect(Drawing, drawings))
    end
end

"""
    figure_to_json(figure::GraphFigure)::String

The JSON text of the Plotly `figure` of a [`GraphFigure`](@ref), which any language's Plotly binding reads.
"""
function figure_to_json(figure::GraphFigure)::String
    return figure_json(figure.figure)
end

"""
    compile_graph(graph::Graph; size::MaybePixelSize = MaybePixelSize())::GraphFigure

Compile a graph to a [`GraphFigure`](@ref): its Plotly figure, with the sizes it is laid out at.

The `size` gives the length of each dimension which the graph's configuration leaves free (it gives neither its `size`
nor its `data_size`, see [`FigureConfiguration`](@ref SomeGraphs.SomeGraphsSchema.FigureConfiguration)). A length
left out is Plotly's default: 700 for the width, and 450 for the height. As with the default, the figure grows if its
content needs more. A given length for a dimension which the configuration fixes is an `ArgumentError`. Leaving out the
`size` never fails this way, so one call fits graphs with different configurations.
"""
Base.@nospecializeinfer function compile_graph(
    @nospecialize(graph::Graph);
    size::SomeGraphsSchema.MaybePixelSize = SomeGraphsSchema.MaybePixelSize(),
)::GraphFigure
    free_size = free_figure_size(graph, size)
    figure = with(FREE_FIGURE_SIZE => free_size) do
        return graph_to_figure(graph)
    end
    # Reading a field specializes on the graph (see `getproperty`).
    sizes = graph.configuration.figure.final_sizes  # NOFLOSS
    @assert sizes !== nothing
    return GraphFigure(; figure, sizes = schema_graph_sizes(sizes), graph_kind = graph_kind_name(graph))
end

# The sizes of the schema for the hand-written `sizes` which the layout gives.
function schema_graph_sizes end

"""
    render_graph(
        graph::Graph;
        format::DrawingFormat,
        size::MaybePixelSize = MaybePixelSize(),
    )::Drawing

Render a graph as a [`Drawing`](@ref) in the `format`. A static drawing (PNG, SVG or PDF) is drawn at the `size`, as
[`compile_graph`](@ref) takes it. Rendering it starts a headless Chrome, which is slow the first time (see
[`SomeGraphs.ExportDriver`](@ref)). An HTML page takes no `size`, since it lays out the graph at each size it is shown
at. Any given length for it is an `ArgumentError`. In a notebook, rendering an HTML page or a PDF also renders the
graph's PNG, which the notebook shows where the page or the PDF doesn't show (see [`show_graph`](@ref)).
"""
function render_graph end

# Render a `graph` as a drawing in the `format` at the `size` (see `render_graph`). An HTML page names the files of its
# downloads by the `base_path` (see `graph_to_html`), or by the graph's kind if it is `nothing`. An HTML or a PDF
# drawing which `is_shown` in a notebook also holds the graph's PNG. An HTML one also holds its page for the notebook.
function rendered_drawing end

"""
    show_graph(
        graph::Graph;
        format::DrawingFormat = default_figure_format(),
        directory::Maybe{AbstractString} = default_figure_directory(),
        base_path::AbstractString = <the graph's kind>,
        size::MaybePixelSize = MaybePixelSize(),
    )::Drawing

    show_graph(
        drawing::Drawing;
        directory::Maybe{AbstractString} = default_figure_directory(),
        base_path::AbstractString = <the drawing's graph kind>,
    )::Drawing

Show a graph or a [`Drawing`](@ref), and return the drawing. A graph is rendered first, in the `format` at the `size`
(see [`render_graph`](@ref)). The drawing is saved to a file in the `directory`, as [`save_graph`](@ref) does, if the
`directory` isn't `nothing`. The default `format` and `directory` are set by [`set_figure_defaults`](@ref). So by
default, a script saves the graph as a PNG in the working directory.

This displays nothing. A notebook displays the returned drawing if it is the value of a cell. So a `show_graph` which
isn't the last value of its cell displays nothing. A PNG or an SVG drawing displays as its image. An HTML or a PDF
drawing displays only if it was rendered in the notebook. An HTML drawing then displays as its page. A PDF drawing
then displays in the browser's PDF viewer. Each also holds a PNG of the graph. The notebook shows the PNG wherever the
page or the PDF doesn't show (e.g. in an untrusted notebook). Some [`Drawings`](@ref) display one after another, in one
output.

!!! warning

    If the `directory` is `nothing`, nothing is saved, even if a `base_path` is given. In a notebook, the default
    directory is `nothing`. To save the file, give a `directory` (e.g. `"."`), or use [`save_graph`](@ref).
"""
Base.@nospecializeinfer function show_graph(
    @nospecialize(graph::AnyGraph);
    format::DrawingFormat = default_figure_format(),
    directory::Maybe{AbstractString} = default_figure_directory(),
    base_path::AbstractString = DEFAULT_BASE_PATHS[graph_kind_name(graph)],
    size::SomeGraphsSchema.MaybePixelSize = SomeGraphsSchema.MaybePixelSize(),
)::Drawing
    return show_graph(rendered_drawing(graph, format, size, base_path, is_in_notebook()); directory, base_path)
end

function show_graph(
    drawing::Drawing;
    directory::Maybe{AbstractString} = default_figure_directory(),
    base_path::AbstractString = DEFAULT_BASE_PATHS[drawing.graph_kind],
)::Drawing
    if directory !== nothing
        save_graph(drawing; directory, base_path)
    end
    return drawing
end

function Base.show(io::IO, drawing::Drawing)::Nothing
    print(io, "Drawing($(drawing.format), $(drawing.graph_kind), $(sizeof(drawing.content)) bytes)")
    return nothing
end

function Base.showable(::MIME"image/png", drawing::Drawing)::Bool
    return drawing.format == PngFormat
end

function Base.show(io::IO, ::MIME"image/png", drawing::Drawing)::Nothing
    @assert drawing.format == PngFormat
    write(io, drawing.content)
    return nothing
end

function Base.showable(::MIME"image/svg+xml", drawing::Drawing)::Bool
    return drawing.format == SvgFormat
end

function Base.show(io::IO, ::MIME"image/svg+xml", drawing::Drawing)::Nothing
    @assert drawing.format == SvgFormat
    write(io, drawing.content)
    return nothing
end

"""
    save_graph(
        graph::Graph;
        format::DrawingFormat = default_figure_format(),
        directory::Maybe{AbstractString} = default_figure_directory(),
        base_path::AbstractString = <the graph's kind>,
        size::MaybePixelSize = MaybePixelSize(),
    )::Nothing

    save_graph(
        drawing::Drawing;
        directory::Maybe{AbstractString} = default_figure_directory(),
        base_path::AbstractString = <the drawing's graph kind>,
    )::Nothing

    save_graph(graph::Graph; output_file::AbstractString, standalone::Bool = false)::Nothing

Save a graph or a [`Drawing`](@ref) to a file, and display nothing. A graph is rendered first, in the `format` at the
`size` (see [`render_graph`](@ref)). The default `format` and `directory` are set by [`set_figure_defaults`](@ref). If
the `directory` is `nothing`, the file is in the working directory.

The file's path is the `base_path`, plus the suffix of the format (`.png`, `.svg`, `.pdf`, `.html` or
`.standalone.html`). A relative base path is in the `directory`. By default, the base path is the graph's kind in snake
case, without `Graph` (e.g. `heatmap`). A base path which already ends with one of these suffixes is an
`ArgumentError`. When a graph is saved as an HTML page, the page's download button names its files by the base path
too.

Saving the same file twice in one Julia process is an `ArgumentError`, since the second save would overwrite the
first. Pass another `base_path` to save another file. The exception is a notebook cell which runs again, and saves the
file it saved in its earlier run. Saving it twice in the same run of a cell is still an error. If the front end doesn't
identify its cells, any later run may save the file again. Pluto doesn't count the runs of a cell, so a Pluto cell may
always save its own files again.

An `output_file` saves the graph to that file instead, and the other parameters but `standalone` are ignored. It may be
saved any number of times. The format is deduced from the suffix of the file name. An `.html` file is the page
[`graph_to_html`](@ref) gives, which includes plotly.js if `standalone`. The downloads of the page are named by the
file's name, without its `.html` (or `.standalone.html`, for a standalone page).
"""
Base.@nospecializeinfer function save_graph(
    @nospecialize(graph::AnyGraph);
    output_file::Maybe{AbstractString} = nothing,
    standalone::Bool = false,
    format::DrawingFormat = default_figure_format(),
    directory::Maybe{AbstractString} = default_figure_directory(),
    base_path::AbstractString = DEFAULT_BASE_PATHS[graph_kind_name(graph)],
    size::SomeGraphsSchema.MaybePixelSize = SomeGraphsSchema.MaybePixelSize(),
)::Nothing
    if output_file === nothing
        path = drawing_file_path(directory, base_path, format)
        save_drawing_file(path, rendered_drawing(graph, format, size, base_path, false).content)
    elseif endswith(output_file, ".html")
        suffix = standalone && endswith(output_file, ".standalone.html") ? ".standalone.html" : ".html"
        output_base_path = output_file[1:(end - length(suffix))]
        write(output_file, graph_to_html(graph; standalone, base_path = output_base_path))
    else
        write(output_file, graph_to_image(graph; format = splitext(output_file)[2][2:end]))
    end
    return nothing
end

function save_graph(
    drawing::Drawing;
    directory::Maybe{AbstractString} = default_figure_directory(),
    base_path::AbstractString = DEFAULT_BASE_PATHS[drawing.graph_kind],
)::Nothing
    save_drawing_file(drawing_file_path(directory, base_path, drawing.format), drawing.content)
    return nothing
end

# A run of a notebook cell: the id of the cell (`nothing` if the front end gives none), and the index of the run
# (`nothing` if the front end doesn't count its runs, as Pluto doesn't).
struct CellRun
    cell_id::Maybe{String}
    run_index::Maybe{Int}
end

# The files saved by this process, each with the run of the notebook cell which saved it (`nothing` if it wasn't saved
# in a notebook, e.g. by a script).
const SAVED_FILES = Dict{String, Maybe{CellRun}}()
const SAVED_FILES_LOCK = ReentrantLock()

# Write the `content` of a drawing to the file at the `path`, unless this process already saved it (see
# `is_saved_again_allowed`).
function save_drawing_file(path::AbstractString, content::Union{Vector{UInt8}, String})::Nothing
    absolute_path = abspath(path)
    cell_run = current_cell_run()
    lock(SAVED_FILES_LOCK) do
        if haskey(SAVED_FILES, absolute_path) && !is_saved_again_allowed(SAVED_FILES[absolute_path], cell_run)
            throw(
                ArgumentError(
                    "the file was already saved by another call: $(path)\n" *
                    "(saving it again would overwrite it; pass another base_path to save another file)",
                ),
            )
        end
        write(path, content)
        SAVED_FILES[absolute_path] = cell_run
        return nothing
    end
    return nothing
end

# Whether a file which was saved in the `saved_run` may be saved again in the `cell_run`. A notebook cell may save again
# the file it saved in an earlier run, but not one it saved in the same run, or one which another cell saved. If the
# front end gives no cell ids, all its cells count as one. If it doesn't count its runs (as Pluto doesn't), each save
# counts as a later run. Outside a notebook, a file is never saved again.
function is_saved_again_allowed(saved_run::Maybe{CellRun}, cell_run::Maybe{CellRun})::Bool
    if saved_run === nothing || cell_run === nothing || saved_run.cell_id != cell_run.cell_id
        return false
    else
        return cell_run.run_index === nothing || saved_run.run_index != cell_run.run_index
    end
end

# The run of the notebook cell which is running, or `nothing` outside a notebook. The id of the cell is read from the
# internals of IJulia or Pluto, which have no API for it. If they change, the cell's id is `nothing`.
function current_cell_run()::Maybe{CellRun}
    if is_in_ijulia()
        ijulia = getfield(Main, :IJulia)  # UNTESTED
        return CellRun(ijulia_cell_id(ijulia_run_request(ijulia)), ijulia.n)  # UNTESTED
    elseif is_in_pluto()
        return CellRun(pluto_cell_id(getfield(Main, :PlutoRunner)), nothing)  # UNTESTED
    else
        return nothing
    end
end

# The request to run the running cell, which IJulia keeps (`nothing` if IJulia keeps it elsewhere).
function ijulia_run_request(ijulia::Module)::Any  # UNTESTED
    kernel = isdefined(ijulia, :_default_kernel) ? getfield(ijulia, :_default_kernel) : nothing  # UNTESTED
    return hasproperty(kernel, :execute_msg) ? getproperty(kernel, :execute_msg) : nothing  # NOJET # UNTESTED
end

# Whether a `run_request` (see `ijulia_run_request`) came from a notebook. A notebook gives the id of the cell (as
# JupyterLab and VS Code do), or can't ask for input (as `jupyter nbconvert --execute` can't). A console (`jupyter
# console`, qtconsole) does neither. A request which has neither field counts as a notebook's.
function is_notebook_run_request(run_request::Any)::Bool
    return ijulia_cell_id(run_request) !== nothing || !ijulia_allows_input(run_request)
end

# The id of the running cell, which the notebook gives in the metadata of its `run_request` (`nothing` if it gives
# none, e.g. in a console).
function ijulia_cell_id(run_request::Any)::Maybe{String}
    metadata = run_request_part(run_request, :metadata)
    cell_id = metadata === nothing ? nothing : get(metadata, "cellId", nothing)
    return cell_id isa AbstractString ? String(cell_id) : nothing
end

# Whether the `run_request` says that the cell may ask for input (as a console's does).
function ijulia_allows_input(run_request::Any)::Bool
    content = run_request_part(run_request, :content)
    return content !== nothing && get(content, "allow_stdin", nothing) === true
end

# The dictionary of a `part` of a `run_request` (`nothing` if it has none).
function run_request_part(run_request::Any, part::Symbol)::Maybe{AbstractDict}
    value = hasproperty(run_request, part) ? getproperty(run_request, part) : nothing
    return value isa AbstractDict ? value : nothing
end

# The id of the running cell of a Pluto notebook.
function pluto_cell_id(pluto_runner::Module)::Maybe{String}  # UNTESTED
    if isdefined(pluto_runner, :currently_running_cell_id)  # UNTESTED
        cell_id = getfield(pluto_runner, :currently_running_cell_id)  # UNTESTED
        if cell_id isa Ref  # UNTESTED
            return string(cell_id[])  # UNTESTED
        end
    end
    return nothing  # UNTESTED
end

# The path of the file of a drawing in the `format`: the `base_path` plus the format's suffix, in the `directory` (the
# working directory if it is `nothing`) if the base path is relative. A base path which already ends with the suffix of
# a format is an `ArgumentError`.
function drawing_file_path(directory::Maybe{AbstractString}, base_path::AbstractString, format::DrawingFormat)::String
    for suffix in values(FILE_SUFFIXES)
        if endswith(base_path, suffix)
            throw(ArgumentError("the base path ends with the suffix of a format ($(suffix)): $(base_path)"))
        end
    end
    return joinpath(something(directory, "."), base_path * FILE_SUFFIXES[string(format)])
end

# The format and the directory which `set_figure_defaults` set, or `nothing` until it sets them. The directory is
# wrapped in a `Some`, since it may be `nothing`.
const FIGURE_FORMAT = Ref{Maybe{DrawingFormat}}(nothing)
const FIGURE_DIRECTORY = Ref{Maybe{Some{Maybe{AbstractString}}}}(nothing)

# The draw rate which `set_figure_defaults` set.
const DRAW_SECONDS_PER_ENTRY = Ref{Float64}(2.0 / 10^4)

# The package manifest of the vendored SomeGraphs.js.
const SOME_GRAPHS_JS_MANIFEST_PATH = joinpath(dirname(@__DIR__), "vendored", "package.json")

include_dependency(SOME_GRAPHS_JS_MANIFEST_PATH)

# The version of the vendored SomeGraphs.js. It ends with `-dev` between its releases.
const SOME_GRAPHS_JS_VERSION = String(JSON.parse(read(SOME_GRAPHS_JS_MANIFEST_PATH, String))["version"])

"""
    set_figure_defaults(;
        format::DrawingFormat = default_figure_format(),
        directory::Maybe{AbstractString} = default_figure_directory(),
        draw_seconds_per_entry::Real = default_draw_seconds_per_entry(),
    )::Nothing

Set the default `format` and the default `directory` of showing and saving a graph (see [`show_graph`](@ref) and
[`save_graph`](@ref)), and the `draw_seconds_per_entry` (see [`default_draw_seconds_per_entry`](@ref)). A left out
argument keeps that default as it is.
"""
function set_figure_defaults(;
    format::DrawingFormat = default_figure_format(),
    directory::Maybe{AbstractString} = default_figure_directory(),
    draw_seconds_per_entry::Real = default_draw_seconds_per_entry(),
)::Nothing
    if !(draw_seconds_per_entry >= 0)
        throw(ArgumentError("invalid draw_seconds_per_entry: $(draw_seconds_per_entry)\nis not at least 0"))
    end
    FIGURE_FORMAT[] = format
    FIGURE_DIRECTORY[] = Some{Maybe{AbstractString}}(directory)
    DRAW_SECONDS_PER_ENTRY[] = Float64(draw_seconds_per_entry)
    return nothing
end

"""
    default_draw_seconds_per_entry()::Float64

How long drawing a graph may take, in seconds per data entry, when rendering it (see [`render_graph`](@ref)). Drawing
a graph may take this long for each of its data entries, on top of the 3 seconds any step of rendering may take. A
longer draw fails the rendering. It is set by [`set_figure_defaults`](@ref). Until set, it is `0.0002`.
"""
function default_draw_seconds_per_entry()::Float64
    return DRAW_SECONDS_PER_ENTRY[]
end

"""
    default_figure_format()::DrawingFormat

The default format of showing and saving a graph (see [`show_graph`](@ref) and [`save_graph`](@ref)). It is set by
[`set_figure_defaults`](@ref). Until set, it is `PngFormat` outside a notebook (e.g. in a script or a Jupyter console).
In a notebook (Jupyter or Pluto) it is `HtmlFormat`. Between releases of SomeGraphs.js, it is `StandaloneHtmlFormat` in
a notebook instead, since a small page loads the released scripts from the web.
"""
function default_figure_format()::DrawingFormat
    return something(FIGURE_FORMAT[], is_in_notebook() ? notebook_figure_format(SOME_GRAPHS_JS_VERSION) : PngFormat)
end

# The default format in a notebook, given the `version` of SomeGraphs.js: `StandaloneHtmlFormat` if it ends with
# `-dev`, and `HtmlFormat` otherwise.
function notebook_figure_format(version::AbstractString)::DrawingFormat
    return endswith(version, "-dev") ? StandaloneHtmlFormat : HtmlFormat
end

"""
    default_figure_directory()::Maybe{AbstractString}

The default directory of showing and saving a graph (see [`show_graph`](@ref) and [`save_graph`](@ref)). It is set by
[`set_figure_defaults`](@ref). Until set, it is `nothing` in a notebook (Jupyter or Pluto), so [`show_graph`](@ref)
saves no file there. Elsewhere (e.g. in a script or a Jupyter console) it is `"."`.
"""
function default_figure_directory()::Maybe{AbstractString}
    return something(FIGURE_DIRECTORY[], Some(is_in_notebook() ? nothing : "."))
end

# Whether this runs in a notebook: a Jupyter kernel or a Pluto notebook.
function is_in_notebook()::Bool
    return is_in_ijulia() || is_in_pluto()
end

# Whether this runs in a Jupyter notebook: in an IJulia kernel (as IJulia's `inited` says), running a cell which a
# notebook sent (see `is_notebook_run_request`).
function is_in_ijulia()::Bool
    if isdefined(Main, :IJulia) && getfield(Main, :IJulia).inited
        return is_notebook_run_request(ijulia_run_request(getfield(Main, :IJulia)))  # UNTESTED
    else
        return false
    end
end

# Whether this runs in a Pluto notebook.
function is_in_pluto()::Bool
    return isdefined(Main, :PlutoRunner)
end

# The size of the free dimensions of the figure of a `graph`, given the `size` of a call: each given length, or Plotly's
# default. Fails if a given length is for a dimension which the configuration fixes, by its `size` or its `data_size`.
Base.@nospecializeinfer function free_figure_size(
    @nospecialize(graph::Graph),
    size::SomeGraphsSchema.MaybePixelSize,
)::PixelSize
    # Reading a field specializes on the graph (see `getproperty`).
    figure_configuration = graph.configuration.figure  # NOFLOSS
    for dimension in (:width, :height)
        given_length = getfield(size, dimension)
        if given_length !== nothing
            for field in (:size, :data_size)
                fixed = getfield(getfield(figure_configuration, field), dimension)
                if fixed !== nothing
                    throw(
                        ArgumentError(
                            "can't specify the $(dimension) of the size: $(given_length)\n" *
                            "for graph.configuration.figure.$(field).$(dimension): $(fixed)",
                        ),
                    )
                end
            end
        end
    end
    return PixelSize(something(size.width, PLOTLY_DEFAULT_WIDTH), something(size.height, PLOTLY_DEFAULT_HEIGHT))
end

# The kind of a `graph`, as the wire names it (e.g. `"PointsGraph"` for a graph of `PointsGraphData`).
Base.@nospecializeinfer function graph_kind_name(@nospecialize(graph::AnyGraph))::String
    # Reading a field specializes on the graph (see `getproperty`).
    data_name = string(nameof(typeof(graph.data)))  # NOFLOSS
    @assert endswith(data_name, "GraphData")
    return data_name[1:(end - length("Data"))]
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

# The color scales which Julia's blend reads, by their names, as the generated `NAMED_COLOR_SCALES` has them. A name may
# add the suffixes of a `NamedPalette`, whose scales `ensure_cached_scale` computes and caches. Access it only while
# holding the `JULIA_COLOR_SCALES_LOCK`.
const JULIA_COLOR_SCALES = Dict{String, ContinuousColors}([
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

# The lock of the `JULIA_COLOR_SCALES` and the `CACHED_COLOR_SCALES`.
const JULIA_COLOR_SCALES_LOCK = ReentrantLock()

const CACHED_COLOR_SCALES = Dict{String, ContinuousColors}()

function ensure_cached_scale(context::ValidationContext, palette::AbstractString)::ContinuousColors
    return lock(JULIA_COLOR_SCALES_LOCK) do
        actual_palette = get(CACHED_COLOR_SCALES, palette, nothing)
        if actual_palette === nothing
            parts = split(palette, "_")

            actual_palette = get(JULIA_COLOR_SCALES, parts[1], nothing)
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
        palette::Union{AbstractString, NumericPalette, ContinuousColors} = "HSV",
        empty_color::Maybe{AbstractString} = EMPTY_CATEGORY_COLOR,
    )::ComputedCategoricalPalette

A [`ComputedCategoricalPalette`](@ref SomeGraphs.SomeGraphsSchema.ComputedCategoricalPalette) of the string `values`,
whose colors are taken from the `palette` when the graph is drawn. The `palette` is the name of a color scale, which may
have suffixes (see [`NamedPalette`](@ref SomeGraphs.SomeGraphsSchema.NamedPalette)), or a color scale given by its
values and colors. The empty value takes none of these colors. If it is one of the `values`, it gets the `empty_color`.
If the `empty_color` is `nothing`, the `values` can't be empty.

!!! note

    This is *not* the best way to color categorical data. It is merely an adequate one for quick and dirty results. A
    manually created palette would be better for a low number of values, and for a high number of values, `HSV` uses
    only a 1D subset of the 3D color space.
"""
function categorical_palette(
    values::Union{AbstractSet{<:AbstractString}, AbstractVector{<:AbstractString}};
    palette::Union{AbstractString, SomeGraphsSchema.NumericPalette, ContinuousColors} = "HSV",
    empty_color::Maybe{AbstractString} = EMPTY_CATEGORY_COLOR,
)::SomeGraphsSchema.ComputedCategoricalPalette
    return SomeGraphsSchema.ComputedCategoricalPalette(;
        categories = values isa AbstractSet ? collect(values) : values,
        palette = convert(SomeGraphsSchema.NumericPalette, palette),
        empty_color = empty_color === nothing ? nothing : String(empty_color),
    )
end

# The colors of the string `values` in Julia's blend, which the layout and MetacellsGraphs.jl's `get_category_colors`
# use. It gives each unique non-empty value, in sorted order, the color of the continuous `palette` (a name, or a scale
# from 0 to 1) at `index / n`. The empty value, if any, gets the `empty_color`, after the others. TS's blend of a
# `ComputedCategoricalPalette` may differ from it by one step of a channel.
function julia_categorical_palette(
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

# The categorical palette of the set of `values`, in the continuous `palette` (see `julia_categorical_palette`).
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

# A graph's configuration: a hand-written one, which the layout validates, or a generated one. Both have the same
# fields, so the facts of their axes are read the same way, by the names of their kinds and fields.
const AnyGraphConfiguration = Union{AbstractGraphConfiguration, SomeGraphsSchema.AbstractGraphConfiguration}

const NOT_POSITIONED_REASON = "for an axis which isn't positioned"

# Why the series axis of distributions which overlay each other has no title, ticks or scale.
const OVERLAY_REASON = "for overlay (no graph.configuration.sub_graphs.separate)"

# What hides each leaf field of an axis (see `AXIS_FIELD_HIDERS`), by the field's path in the axis.
const HIDERS_PER_AXIS_PATH = Dict{String, Vector{String}}(SomeGraphsSchema.AXIS_FIELD_HIDERS)

# The names of the `DENSITY_STYLES`, which the styles of the hand-written configurations have too.
const DENSITY_STYLE_NAMES = String[string(style) for style in SomeGraphsSchema.DENSITY_STYLES]

# What a graph draws of the axis at the `axis_field` of its `configuration` (see `AXIS_FACTS`): the reason of each fact
# which holds, by the fact. It is `nothing` if the field isn't an axis.
Base.@nospecializeinfer function axis_facts(
    @nospecialize(configuration::AnyGraphConfiguration),
    axis_field::AbstractString,
)::Maybe{Dict{String, String}}
    conditions_per_axis = get(SomeGraphsSchema.AXIS_FACTS, String(nameof(typeof(configuration))), nothing)
    if conditions_per_axis === nothing
        return nothing
    end
    conditions = get(conditions_per_axis, axis_field, nothing)
    if conditions === nothing
        return nothing
    end
    reason_per_fact = Dict{String, String}()
    for (fact, condition) in conditions
        if is_axis_fact_condition(configuration, condition)
            reason_per_fact[fact] = axis_fact_reason(configuration, axis_field, fact, condition)
        end
    end
    return reason_per_fact
end

# Whether the `condition` of a fact of an axis holds for a graph's `configuration` (see `AXIS_FACTS`).
Base.@nospecializeinfer function is_axis_fact_condition(
    @nospecialize(configuration::AnyGraphConfiguration),
    condition::AbstractString,
)::Bool
    if condition == "always"
        return true
    elseif condition == "separate"
        return is_separate_distributions(configuration)
    elseif condition == "overlay"
        return !is_separate_distributions(configuration)
    else
        @assert condition == "no_density_scale"
        return !(string(configuration.distribution.style) in DENSITY_STYLE_NAMES)
    end
end

# Whether a graph's `configuration` is of distributions which are drawn separately.
Base.@nospecializeinfer function is_separate_distributions(@nospecialize(configuration::AnyGraphConfiguration))::Bool
    return nameof(typeof(configuration)) == :DistributionsGraphConfiguration && configuration.sub_graphs.separate
end

# Why a `fact` of the axis at the `axis_field` of a graph's `configuration` holds, by its `condition`. A fact which
# always holds has the reason of its axis.
Base.@nospecializeinfer function axis_fact_reason(
    @nospecialize(configuration::AnyGraphConfiguration),
    axis_field::AbstractString,
    fact::AbstractString,
    condition::AbstractString,
)::String
    if condition == "separate"
        return "with graph.configuration.sub_graphs.separate"
    elseif condition == "overlay"
        return OVERLAY_REASON
    elseif condition == "no_density_scale"
        return "for graph.configuration.distribution.style: $(configuration.distribution.style)"
    elseif fact == "not_positioned"
        return NOT_POSITIONED_REASON
    elseif axis_field == "bar_axis"
        @assert fact == "not_numeric"
        return "for the names of the bars"
    else
        @assert fact == "not_numeric" && axis_field == "series_axis"
        return is_separate_distributions(configuration) ? "for the cross-series names" : OVERLAY_REASON
    end
end

# The value of the field at the dotted `path` in a `value`. A `path` which isn't a field's is an `ArgumentError`.
Base.@nospecializeinfer function field_value(@nospecialize(value::Any), path::AbstractString)::Any
    for field in split(path, ".")
        field_name = Symbol(field)
        if !hasfield(typeof(value), field_name)
            throw(ArgumentError("no field at the path: $(path)"))
        end
        value = getfield(value, field_name)
    end
    return value
end

# Whether the `left` and `right` values of a field are equal. A function barrier for their types. Julia's system image
# holds `isequal` of two `Bool` or two `Int` values only inferred. A package's cache can't add native code to it, so a
# dynamic call of it would compile it in each session (see `dict_value`).
function are_equal_field_values(left::Any, right::Any)::Bool
    return isequal(left, right)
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
    @nospecialize(configuration::AnyGraphConfiguration);
    path::AbstractString,
)::Bool
    return irrelevant_field_reason(configuration, path) === nothing
end

# Why the graph doesn't draw the field at the `path` of its `configuration` (see `is_relevant_field`), or `nothing` if
# it does. The first of the things which hide the field (see `AXIS_FIELD_HIDERS`) which holds gives the reason.
Base.@nospecializeinfer function irrelevant_field_reason(
    @nospecialize(configuration::AnyGraphConfiguration),
    path::AbstractString,
)::Maybe{String}
    parts = split(path, "."; limit = 2)
    if length(parts) < 2
        return nothing
    end
    axis_field, axis_path = parts
    facts = axis_facts(configuration, axis_field)
    if facts === nothing
        return nothing
    end
    hiders = get(HIDERS_PER_AXIS_PATH, axis_path, nothing)
    if hiders === nothing
        throw(ArgumentError("not a leaf field of an axis: $(path)"))
    end
    axis_configuration = getfield(configuration, Symbol(axis_field))
    for hider in hiders
        reason = axis_field_hider_reason(axis_field, axis_configuration, hider, facts)
        if reason !== nothing
            return reason
        end
    end
    return nothing
end

# Why a `hider` hides a leaf field of the axis at the `axis_field` (see `AXIS_FIELD_HIDERS`), given the `facts` of the
# axis, or `nothing` if it doesn't.
Base.@nospecializeinfer function axis_field_hider_reason(
    axis_field::AbstractString,
    @nospecialize(axis_configuration::Any),
    hider::AbstractString,
    facts::Dict{String, String},
)::Maybe{String}
    if hider == "ticks_hidden"
        return axis_configuration.show_ticks ? nothing : "for graph.configuration.$(axis_field).show_ticks: false"
    elseif hider == "grid_hidden"
        return axis_configuration.show_grid ? nothing : "for graph.configuration.$(axis_field).show_grid: false"
    else
        return get(facts, hider, nothing)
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
    for (axis_path, _) in SomeGraphsSchema.AXIS_FIELD_HIDERS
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

# The hand-written `VectorTitledData`, which the layout reads. See the generated one.
@kwdef mutable struct VectorTitledData
    vector::Maybe{Union{AbstractVector{<:Real}, AbstractVector{<:AbstractString}}} = nothing
    title::Maybe{String} = nothing
end

function visit_graph_parts(visitor::Function, part::VectorTitledData, visited::Base.IdSet)::Nothing
    visit_graph_leaf(visitor, part, visited)
    return nothing
end

# The hand-written `VectorOnlyData`, which the layout reads. See the generated one. Only an `ArrangementData` holds it,
# and that is a leaf, so a walk doesn't reach it.
@kwdef mutable struct VectorOnlyData
    vector::Maybe{Union{AbstractVector{<:Real}, AbstractVector{<:AbstractString}}} = nothing
end

function visit_graph_parts(visitor::Function, part::VectorOnlyData, visited::Base.IdSet)::Nothing  # NOT COMPILED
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
    validate_text_digits(digits, sigdigits)
    return SomeGraphsSchema.NumberFormat(; digits, sigdigits, separated)
end

"""
    scientific_format(; digits::Integer, separated::Bool = true)::ScientificFormat

A [`ScientificFormat`](@ref SomeGraphs.SomeGraphsSchema.ScientificFormat) showing each value as its
[`scientific_text`](@ref) with these keywords (e.g., `1.23e-02` for `0.012345` with 2 digits).
"""
function scientific_format(; digits::Integer, separated::Bool = true)::SomeGraphsSchema.ScientificFormat
    validate_text_digits(digits, nothing)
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
    validate_text_digits(digits, sigdigits)
    return SomeGraphsSchema.PercentFormat(; digits, sigdigits, separated)
end

"""
    log_hover_format(
        hover_format::HoverFormat;
        log_base::Maybe{LogBase},
        percent::Bool = false,
    )::HoverFormat

A [`LogFormat`](@ref SomeGraphs.SomeGraphsSchema.LogFormat) showing each value by the `hover_format`, followed by its
exponent in the `log_base`, marked as the ticks of a `Log2Base` axis are (e.g., `4.00 (\u20822.00)` for `4`, with a
`Log2Base`). This matches an axis or a color scale with this `log_base`. If `percent`, the exponent is of the percent
(`100` times the value), as for an axis whose `scale.percent` is set. The exponent has 2 digits after the decimal point.
A value which isn't positive has no exponent. Without a `log_base`, this is just the `hover_format`. With a
`log_base`, the `hover_format` must not already have an exponent.
"""
function log_hover_format(
    hover_format::SomeGraphsSchema.HoverFormat;
    log_base::Maybe{SomeGraphsSchema.LogBase},
    percent::Bool = false,
)::SomeGraphsSchema.HoverFormat
    if log_base === nothing
        return hover_format
    end
    if !(hover_format isa SomeGraphsSchema.BaseHoverFormat)
        throw(ArgumentError("the hover_format of a log_hover_format already has an exponent"))
    end
    return SomeGraphsSchema.LogFormat(; format = hover_format, log_base, percent)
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

# The hand-written `HoverFormat` of the schema's `DEFAULT_HOVER_FORMAT`, which the layout reads. A floating point value
# has 3 significant digits, and any other value is as Julia prints it. Its `javascript` and `plotly` halves are those of
# floating point values, since a browser holds every number as one.
const DEFAULT_SOME_GRAPHS_HOVER_FORMAT =
    let float_format = some_graphs_hover_format(SomeGraphsSchema.DEFAULT_HOVER_FORMAT)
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
    groups::VectorOnlyData = VectorOnlyData()
    subgroups::VectorOnlyData = VectorOnlyData()
    order_by::VectorOnlyData = VectorOnlyData()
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

# The hand-written `MatrixTitledData`, which the layout reads. See the generated one.
@kwdef mutable struct MatrixTitledData
    matrix::Maybe{AbstractMatrix{<:Real}} = nothing
    title::Maybe{String} = nothing
end

function visit_graph_parts(visitor::Function, part::MatrixTitledData, visited::Base.IdSet)::Nothing
    visit_graph_leaf(visitor, part, visited)
    return nothing
end

function MatrixTitledData(matrix::AbstractMatrix{<:Real})::MatrixTitledData
    return MatrixTitledData(; matrix)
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
    values::VectorTitledData = VectorTitledData()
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
