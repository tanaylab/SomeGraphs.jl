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
export compile_graph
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
import ..SomeGraphsSchema.DEFAULT_BASE_PATHS
import ..SomeGraphsSchema.DrawingFormat
import ..SomeGraphsSchema.FILE_SUFFIXES
import ..SomeGraphsSchema.HtmlFormat
import ..SomeGraphsSchema.PdfFormat
import ..SomeGraphsSchema.PngFormat
import ..SomeGraphsSchema.StandaloneHtmlFormat
import ..SomeGraphsSchema.SvgFormat
import ..Validations.Maybe

"""
The type of a rendered graph which Julia knows how to display.

A plotly figure contains everything needed to display an interactive graph (or generate a static one on disk). It can
also be converted to a JSON string for handing it over to a different programming language (e.g., to be used to display
the interactive graph in a Python Jupyter notebook, given an appropriate wrapper code).
"""
const PlotlyFigure = Plot

"""
A configuration of a [`Graph`](@ref) specifies how to display the data while being (as much as possible) independent of
the data itself. That is, it should be possible to apply the same configuration to multiple sets of data to generate
multiple similar graphs. In some cases (e.g., colors) you can specify a default in the configuration and override it for
specific entities in the data.
"""
abstract type AbstractGraphConfiguration <: Validated end

# A function is compiled once for all the kinds of configurations. It reads their fields by name, or reaches the work of
# each kind by a dynamic dispatch.
function TanayLabUtilities.Types.is_unspecialized_type(::Type{<:AbstractGraphConfiguration})::Bool
    return true
end

"""
Some data of a [`Graph`](@ref) specifies what to display the data while being (as much as possible) independent of how
to display it. That is, it should be possible to apply multiple sets of data to the same configuration to to generate
multiple similar graphs. In some cases (e.g., colors) you can specify a default in the configuration and override it for
specific entities in the data.
"""
abstract type AbstractGraphData <: Validated end

"""
One of the several parts a graph can be built from: a series of bars, a line, a distribution. Every part has its own
`name` (shown in the legend), a `hover` prefixed to the hover of each of its entries, an `is_shown` which leaves it out
of the graph, and a `color`. It also holds the `entities` of its entries (the `bars` of a series of bars, the `points`
of a line). In addition it holds whatever other data is needed forthe part - `values` or `x` and `y` coordinates,
`width`, etc.
"""
abstract type AbstractPartData end

"""
The type of a figure we can display. This is a combination of some [`AbstractGraphData`](@ref) and
[`AbstractGraphConfiguration`](@ref). Accessing the `.fig` property of the graph will return it as a `PlotlyFigure`,
which can be displayed in interactive environments (such as Jupyter notebooks or a Plotly-aware IDE). Accessing the
`.json` property will return the same figure as a JSON string, for handing the graph over to another programming
language (e.g., to display it in a Python or R Jupyter notebook), and the `.scripted_json` property a `ScriptedFigure`
(see [`FigureKind`](@ref)), for a front end which runs [`SOME_GRAPHS_SCRIPT`](@ref). Accessing the `.html` property will
return it as an HTML page, which loads plotly.js and SomeGraphs.js from the internet, and the `.standalone_html`
property as a page which includes them, so it works offline (see [`graph_to_html`](@ref)). Accessing the `.svg` or
`.png` property will return the graph as a static image (see [`graph_to_image`](@ref)). Accessing the `.sizes` property
will return the sizes of its figure in pixels, including the smallest figure it fits in (see [`GraphSizes`](@ref)).

!!! note

    You should call [`save_graph`](@ref) to save the graph to a file, instead of calling `savefig` on the `.fig`,
    because the latter does't obey the graph size, because Plotly.
"""
@kwdef mutable struct Graph{D <: AbstractGraphData, C <: AbstractGraphConfiguration} <: Validated  # NOJET
    data::D = D()
    configuration::C = C()
end

# A function is compiled once for all the kinds of graphs. The work of each kind is reached by a dynamic dispatch.
function TanayLabUtilities.Types.is_unspecialized_type(::Type{<:Graph})::Bool
    return true
end

Base.@nospecializeinfer function Base.show(io::IO, @nospecialize(graph::Graph))::Nothing
    print(io, "$(typeof(graph)) (use .fig to show the graph)")
    return nothing
end

# A property is computed by the method of `graph_property` for its name. The name is a constant at almost every call,
# so it is propagated, and the method is chosen at compile time (e.g. `graph.data` is just the field). It specializes on
# the graph, so reading a field infers the field's type.
Base.@constprop :aggressive function Base.getproperty(graph::Graph, property::Symbol)  # NOFLOSS
    return graph_property(graph, Val(property))
end

Base.@nospecializeinfer function graph_property(@nospecialize(graph::Graph), ::Val{:fig})::PlotlyFigure
    return graph_to_figure(graph)
end

Base.@nospecializeinfer function graph_property(@nospecialize(graph::Graph), ::Val{:json})::AbstractString
    return Core.invokelatest(graph_to_json, graph)::String  # NOFLOSS
end

Base.@nospecializeinfer function graph_property(@nospecialize(graph::Graph), ::Val{:scripted_json})::AbstractString
    return Core.invokelatest(graph_to_json, graph; kind = ScriptedFigure)::String  # NOFLOSS
end

Base.@nospecializeinfer function graph_property(@nospecialize(graph::Graph), ::Val{:html})::String
    return graph_to_html(graph)
end

Base.@nospecializeinfer function graph_property(@nospecialize(graph::Graph), ::Val{:standalone_html})::String
    return graph_to_html(graph; standalone = true)
end

Base.@nospecializeinfer function graph_property(@nospecialize(graph::Graph), ::Val{:svg})::AbstractString
    return String(graph_to_image(graph; format = "svg"))
end

Base.@nospecializeinfer function graph_property(@nospecialize(graph::Graph), ::Val{:png})::Vector{UInt8}
    return graph_to_image(graph; format = "png")
end

# Any other property is a field, of whatever type it has. It specializes on the graph, so it infers the field's type.
function graph_property(graph::Graph, ::Val{name}) where {name}  # NOFLOSS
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

Base.@nospecializeinfer function visit_graph_parts(
    visitor::Function,
    @nospecialize(part::Graph),
    visited::Base.IdSet,
)::Nothing
    visit_graph_fields(visitor, part, visited)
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

# Plotly's default size of a graph, in pixels.
const PLOTLY_DEFAULT_WIDTH = 700
const PLOTLY_DEFAULT_HEIGHT = 450

"""
    graph_to_image(graph::Graph; format::AbstractString)::Vector{UInt8}

Render a graph as a static image in the `format`, which is `"svg"`, `"png"` or `"pdf"`, in memory. Any other format is
an `ArgumentError`. Unlike the Plotly `savefig` function, this obeys the `size` of the graph's figure configuration: the
image is exactly that size. A graph which doesn't set them gets Plotly's default size (700 by 450 pixels), as an
interactive graph does, unless its content needs a larger figure (see [`GraphSizes`](@ref)). Rendering an image starts
a headless Chrome, which is slow the first time (see [`SomeGraphs.ExportDriver`](@ref)).

An SVG or a PNG image also holds where the graph's data is drawn in it (the `used_data` of its
[`GraphSizes`](@ref)), so tools can align the data areas of several graphs. An SVG holds it as the attributes
`sg:data-left`, `sg:data-top`, `sg:data-width` and `sg:data-height` of its root, in the namespace
`xmlns:sg="https://github.com/tanaylab/SomeGraphs.jl"`. A PNG holds it as text (`tEXt`) chunks with the same keywords.
The values are whole pixels, from the image's top-left corner.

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
function graph_to_json(graph::Graph; kind::FigureKind = PlainFigure)::AbstractString  # NOFLOSS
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
Base.@nospecializeinfer function clone_graph_sharing_data(@nospecialize(graph::Graph))::Graph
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

"""
    @kwdef mutable struct MarginsConfiguration <: Validated
        left::Int = 10
        bottom::Int = 10
        right::Int = 10
        top::Int = 10
    end

Configure the margins of the graph. Sizes are in pixels (1/96th of an inch). Each margin is the space beyond what lies
on its side of the plot's area: the tick labels and titles of the axes, the titles of the annotations, the figure's
title (above) and the side panel (to the right). The space these take is estimated from their texts, for the widest
labels Plotly may draw. If an estimate falls short and something is clipped, increase that side's margin.
"""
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

"""
    @kwdef mutable struct FontConfiguration <: Validated
        size::Int = 12
        is_bold::Bool = false
        is_italic::Bool = false
    end

Configure the font of some text of the graph: its `size` in pixels (1/96th of an inch), and whether it `is_bold` and
whether it `is_italic`. Every text is written in Lato. Its width is estimated from the Lato face it is drawn in. Each
field holding a font has its own default `size`. By default the titles (of the figure, the axes, the legends and the
annotations) and the labels of points are bold, and the tick labels, the names of entries and the entries of legends
are not.
"""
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

A `width` and a `height`, of any type `T`. Use the aliases [`PixelSize`](@ref) and [`MaybePixelSize`](@ref).
"""
@kwdef mutable struct GenericSize{T}
    width::T
    height::T
end

"""
A [`GenericSize`](@ref) in whole pixels, which are 1/96 of an inch.
"""
const PixelSize = GenericSize{Int}

"""
A [`GenericSize`](@ref) in whole pixels, which may give either or both of the `width` and `height`. A dimension which
is `nothing` isn't given. By default, neither is given.
"""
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

"""
    @kwdef struct PixelRectangle
        left::Int
        top::Int
        width::Int
        height::Int
    end

A rectangle in a figure, in whole pixels. Its `left` and `top` are measured from the figure's top-left corner.
"""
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

"""
    @kwdef struct GraphSizes
        figure::PixelSize
        plot::PixelRectangle
        data::PixelRectangle
        used_data::PixelRectangle
        net_data::PixelSize
        minimal::PixelSize
    end

The sizes of the figure of a graph, in pixels, as its last figure was laid out. Along each axis the figure holds the
margins, the plot's area they leave, and within it the data area, beside the annotations and the dendogram (if any).

  - `figure` is the size of the whole figure.
  - `plot` is the plot's area, which the margins leave in the figure. Its `left` and `top` are the left and top
    margins. The right margin (which includes the side panel of the legends and color scales) is the rest of the
    figure's width, and the bottom margin the rest of its height.
  - `data` is the data area, which is the plot's area less what the graph spends beside it on annotations and
    dendograms. It includes the gaps between groups of entries or between sub-graphs. The annotations between the two
    sides of a mirrored series bars graph are such a gap. A configured `data_size` (see
    [`FigureConfiguration`](@ref)) is the size of this area.
  - `used_data` is the part of the data area which the data is drawn in. Usually this is all of it. A scatter graph
    with the `same_scale` and explicit ranges on both axes is the exception, when its figure's size is known (an image's
    always is). Its data is drawn in a part of the data area, so that a unit has the same length on both axes. This
    part starts at the data area's left and top. SVG and PNG images and HTML pages hold the `used_data` (see
    [`graph_to_image`](@ref) and [`graph_to_html`](@ref)).
  - `net_data` is the size of the net data area, which is the data area less these gaps.
  - `minimal` is the size of the smallest figure whose net data area is large enough (see the `minimal_net_data_size`
    of [`FigureConfiguration`](@ref), the `max_entries_per_pixel` of the sides of a heatmap, and the `same_scale` of a
    scatter graph).

Access it through the graph's `sizes`. Every figure of the graph refreshes it, and asking for it first makes the figure.
"""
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

A graph compiled to a [`PlotlyFigure`](@ref), with the `sizes` it is laid out at (see [`GraphSizes`](@ref)). The
`graph_kind` is the kind of the compiled graph, as the wire names it (e.g. `"HeatmapGraph"`). Its JSON text is given by
[`figure_to_json`](@ref).
"""
@kwdef struct GraphFigure
    figure::PlotlyFigure
    sizes::GraphSizes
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
formats. The `sizes` are those of the drawn figure (see [`GraphSizes`](@ref)). An HTML page has none, since it lays out
the graph at the size it is shown at. The `graph_kind` is the kind of the drawn graph, as in a [`GraphFigure`](@ref).

A `content` of the wrong type for the `format` is an `ArgumentError`. So are `sizes` for an HTML page, and no `sizes`
for another format.
"""
@kwdef struct Drawing
    format::DrawingFormat
    content::Union{Vector{UInt8}, String}
    sizes::Maybe{GraphSizes}
    graph_kind::String
    # The PNG of the graph of an HTML or a PDF drawing rendered in a notebook, which shows where the page or the PDF
    # doesn't.
    _notebook_png::Maybe{Drawing} = nothing
    # The page of an HTML drawing rendered in a notebook, which holds the notebook part of SomeGraphs.js.
    _notebook_page::Maybe{String} = nothing

    function Drawing(
        format::DrawingFormat,
        content::Union{Vector{UInt8}, String},
        sizes::Maybe{GraphSizes},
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
nor its `data_size`, see [`FigureConfiguration`](@ref)). A length left out is Plotly's default: 700 for the width, and
450 for the height. As with the default, the figure grows if its content needs more. A given length for a dimension
which the configuration fixes is an `ArgumentError`. Leaving out the `size` never fails this way, so one call fits
graphs with different configurations.
"""
Base.@nospecializeinfer function compile_graph(
    @nospecialize(graph::Graph);
    size::MaybePixelSize = MaybePixelSize(),
)::GraphFigure
    free_size = free_figure_size(graph, size)
    figure = with(FREE_FIGURE_SIZE => free_size) do
        return graph_to_figure(graph)
    end
    # Reading a field specializes on the graph (see `getproperty`).
    sizes = graph.configuration.figure.final_sizes  # NOFLOSS
    @assert sizes !== nothing
    return GraphFigure(; figure, sizes, graph_kind = graph_kind_name(graph))
end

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
    @nospecialize(graph::Graph);
    format::DrawingFormat = default_figure_format(),
    directory::Maybe{AbstractString} = default_figure_directory(),
    base_path::AbstractString = DEFAULT_BASE_PATHS[graph_kind_name(graph)],
    size::MaybePixelSize = MaybePixelSize(),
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
    @nospecialize(graph::Graph);
    output_file::Maybe{AbstractString} = nothing,
    standalone::Bool = false,
    format::DrawingFormat = default_figure_format(),
    directory::Maybe{AbstractString} = default_figure_directory(),
    base_path::AbstractString = DEFAULT_BASE_PATHS[graph_kind_name(graph)],
    size::MaybePixelSize = MaybePixelSize(),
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
        return CellRun(ijulia_cell_id(ijulia), ijulia.n)  # UNTESTED
    elseif is_in_pluto()
        return CellRun(pluto_cell_id(getfield(Main, :PlutoRunner)), nothing)  # UNTESTED
    else
        return nothing
    end
end

# The id of the running cell, which the notebook gives in the metadata of its request to run it (`nothing` if it gives
# none, e.g. in a console).
function ijulia_cell_id(ijulia::Module)::Maybe{String}  # UNTESTED
    kernel = isdefined(ijulia, :_default_kernel) ? getfield(ijulia, :_default_kernel) : nothing  # UNTESTED
    message = hasproperty(kernel, :execute_msg) ? getproperty(kernel, :execute_msg) : nothing  # UNTESTED
    metadata = hasproperty(message, :metadata) ? getproperty(message, :metadata) : nothing  # UNTESTED
    cell_id = metadata isa AbstractDict ? get(metadata, "cellId", nothing) : nothing  # UNTESTED
    return cell_id isa AbstractString ? String(cell_id) : nothing  # UNTESTED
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

# The package manifest of the vendored SomeGraphs.js.
const SOME_GRAPHS_JS_MANIFEST_PATH = joinpath(dirname(@__DIR__), "vendored", "package.json")

include_dependency(SOME_GRAPHS_JS_MANIFEST_PATH)

# The version of the vendored SomeGraphs.js. It ends with `-dev` between its releases.
const SOME_GRAPHS_JS_VERSION = String(JSON.parse(read(SOME_GRAPHS_JS_MANIFEST_PATH, String))["version"])

"""
    set_figure_defaults(;
        format::DrawingFormat = default_figure_format(),
        directory::Maybe{AbstractString} = default_figure_directory(),
    )::Nothing

Set the default `format` and the default `directory` of showing and saving a graph (see [`show_graph`](@ref) and
[`save_graph`](@ref)). A left out argument keeps that default as it is.
"""
function set_figure_defaults(;
    format::DrawingFormat = default_figure_format(),
    directory::Maybe{AbstractString} = default_figure_directory(),
)::Nothing
    FIGURE_FORMAT[] = format
    FIGURE_DIRECTORY[] = Some{Maybe{AbstractString}}(directory)
    return nothing
end

"""
    default_figure_format()::DrawingFormat

The default format of showing and saving a graph (see [`show_graph`](@ref) and [`save_graph`](@ref)). It is set by
[`set_figure_defaults`](@ref). Until set, it is `PngFormat` outside a notebook (e.g. in a script). In a notebook
(Jupyter or Pluto) it is `HtmlFormat`. Between releases of SomeGraphs.js, it is `StandaloneHtmlFormat` in a notebook
instead, since a small page loads the released scripts from the web.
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
saves no file there. Elsewhere (e.g. in a script) it is `"."`.
"""
function default_figure_directory()::Maybe{AbstractString}
    return something(FIGURE_DIRECTORY[], Some(is_in_notebook() ? nothing : "."))
end

# Whether this runs in a notebook: a Jupyter kernel or a Pluto notebook.
function is_in_notebook()::Bool
    return is_in_ijulia() || is_in_pluto()
end

# Whether this runs in a Jupyter kernel, as IJulia's `inited` says.
function is_in_ijulia()::Bool
    return isdefined(Main, :IJulia) && getfield(Main, :IJulia).inited
end

# Whether this runs in a Pluto notebook.
function is_in_pluto()::Bool
    return isdefined(Main, :PlutoRunner)
end

# The size of the free dimensions of the figure of a `graph`, given the `size` of a call: each given length, or Plotly's
# default. Fails if a given length is for a dimension which the configuration fixes, by its `size` or its `data_size`.
Base.@nospecializeinfer function free_figure_size(@nospecialize(graph::Graph), size::MaybePixelSize)::PixelSize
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
Base.@nospecializeinfer function graph_kind_name(@nospecialize(graph::Graph))::String
    # Reading a field specializes on the graph (see `getproperty`).
    data_name = string(nameof(typeof(graph.data)))  # NOFLOSS
    @assert endswith(data_name, "GraphData")
    return data_name[1:(end - length("Data"))]
end

"""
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

Generic configuration that applies to the whole figure. Each complete [`AbstractGraphConfiguration`](@ref) contains a
`figure` field of this type.

The optional `width` and `height` of the `size` are in pixels, that is, 1/96 of an inch. The `margins` are specified in
the same units.

Instead of the figure's size, you can specify the size of its data area, by the `width` and `height` of the
`data_size` (see [`GraphSizes`](@ref)). The figure's size is then whatever holds this data area, beside the margins,
annotations and dendograms. This gives graphs whose margins, legends or annotations differ data areas of the same size,
so they can be compared on the same page. Specifying both the `size` and the `data_size` of the same dimension is an
error.

You can also manually change the `background_color` (inside the graph's area) and `paper_color` (outside the graph's
area, that is, the margins).

The `title_font` is the font of the figure's title (if the graph's data has one). The title may have several lines,
joined by `<br>`, and the top margin grows to hold them.

The legends and color scales of a graph (see [`LegendConfiguration`](@ref)) are in a side panel to the right of the
plot. The panel is placed in columns, each as wide as its widest legend, and the right margin is the panel's width plus
the `margins.right`. The `legends_gap` (in pixels) separates the plot from the panel, the columns from each other, and
the legends of a column from each other. Widths are in pixels, but heights are fractions of the plot's height, so the
legends follow the plot's height when an interactive graph is resized. When the height isn't specified, the fractions
are computed for Plotly's default height (450 pixels).

A legend taller than the plot is split into adjacent columns, from left to right. Each column but the last is as tall
as the plot, and only the first column has the legend's title. Other legends and color scales may be placed below the
last column. The split is computed for the graph's height, so an interactive graph shown shorter scrolls the entries
of each column.

A size too small for the graph's content is an error. The net data area (see [`GraphSizes`](@ref)) must be at least
the `minimal_net_data_size`, and a side of a heatmap must not have more than its `max_entries_per_pixel`. A scatter
graph with the `same_scale` and explicit ranges on both axes draws its data in a part of the net data area, whose
sides have the ratio of the axes' spans. This part must also be at least the `minimal_net_data_size`. A size
which isn't specified is Plotly's default size (700 by 450 pixels), grown if needed to fit.

The `final_sizes` holds the sizes of the graph's last figure (see [`GraphSizes`](@ref)). Every figure refreshes it;
access it through the graph's `sizes`.
"""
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

"""
The orientation of the values axis in a distribution(s) or bars graph:

`HorizontalValues` - The values are the X axis

`VerticalValues` - The values are the Y axis.

The default depends on the graph (see its configuration).
"""
@enum ValuesOrientation HorizontalValues VerticalValues

"""
Supported bases for taking the log of values (when log scaling is enabled):

  - `Log10Base` converts values to their log (base 10). The ticks show the real values (such as 1, 10, 100 or 1, 2, 5,
    10), using SI suffixes (such as 10k or 1M). Plotly picks the ticks, so they adapt to the size of the graph and to
    zooming.

  - `Log2Base` converts values to their log (base 2). The ticks show the log values, with a subscript 2 prefix.

Stacking can't be combined with a log scale.
"""
@enum LogBase Log10Base Log2Base

"""
    @kwdef mutable struct ScaleConfiguration <: Validated
        minimum::Maybe{Float32} = nothing
        maximum::Maybe{Float32} = nothing
        include_hidden::Bool = true
        log_base::Maybe{LogBase} = nothing
        log_regularization::Float32 = 0
        percent::Bool = false
        ticks_digits::Maybe{Int} = nothing
    end

How to map data values to the range they are shown in. This is the numeric half of an [`AxisConfiguration`](@ref), and
is also what colors and sizes are mapped through, since neither of these is a drawn axis.

Everything is optional; by default, the `minimum` and `maximum` are computed automatically from the data. Entities
hidden by a mask (see [`VectorEntitiesData`](@ref)) still take part in this computation, so hiding some of them does not
move the range. Set `include_hidden` to `false` to compute the range from the shown entities only.

If `log_base` is specified, then the `log_regularization` is added to the value to avoid zero values, and the values
are shown according to the [`LogBase`](@ref). Otherwise, `log_regularization` must be 0.

If `percent` is set, then the values are multiplied by 100 and a `%` suffix is added to the tick labels.

If `ticks_digits` is set, the tick labels show that many digits after the decimal point (e.g., `0.100` with 3 digits).
On a linear scale, this applies to every tick. On a `Log10Base` scale, it applies only to the powers of 10 from 0.001
to 1000 (as far as the digits can show them). The digits between them, and the smaller and larger powers (shown with SI
prefixes, e.g. `10k`), are labeled as usual. On a `Log2Base` scale, it applies to the exponents the ticks show (e.g., an
exponent of `-3.0` with 1 digit). It can't be used for sizes.

The minimum/maximum, data values, color palette values etc. are all in the original scale. That is, you should be able
to control log scale and/or percent scaling without changing anything else.
"""
@kwdef mutable struct ScaleConfiguration <: Validated
    minimum::Maybe{Float32} = nothing
    maximum::Maybe{Float32} = nothing
    include_hidden::Bool = true
    log_base::Maybe{LogBase} = nothing
    log_regularization::Float32 = 0
    percent::Bool = false
    ticks_digits::Maybe{Int} = nothing
end

function visit_graph_parts(visitor::Function, part::ScaleConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_leaf(visitor, part, visited)
    return nothing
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

"""
Where the line of an axis is drawn, with its ticks and their labels, across the other axis:

`EdgePosition` - No line. The ticks and labels are at the edge of the plot.

`MinimumPosition` - At the minimum of the other axis' values.

`ZeroPosition` - At the other axis' 0, which is forced into its range. If 0 can't be shown (a log axis, or an explicit
range which excludes it), at the minimum of the other axis' values.

`ValuePosition` - At the `position_value` of the other axis, which must be in its range.
"""
@enum AxisPosition EdgePosition MinimumPosition ZeroPosition ValuePosition

"""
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

Generic configuration for a drawn graph axis. The `scale` says how the values are mapped to the range they are shown
in (see [`ScaleConfiguration`](@ref)); the rest says how the axis is drawn.

The plot spans exactly the range of the values, after the `minimum` and `maximum` of the `scale` are applied. Markers of
points at the ends of the range aren't clipped: they extend past the plot's border, and the margins grow to hold them.

The `position` is where the line of the axis is drawn, with its ticks and their labels, across the other axis (see
[`AxisPosition`](@ref)); the `position_value` is given only with `ValuePosition`, in the other axis' values. The title
of a positioned axis stays at the edge of the plot. Only the axes of points, line and lines graphs are positioned, at
the minimum of the other axis by default, and the bar axis of bars graphs, at zero by default. Each graph configuration
says whether its axes are positioned. A field of an axis which the graph doesn't draw (e.g., the `position` of an axis
which isn't positioned, or the `ticks_font` if the `show_ticks` isn't set) has no effect, and specifying it is an error
(see [`is_relevant_field`](@ref)).

The `show_ticks` and the `show_grid` (the lines across the plot at the ticks) can be disabled, for a cleaner (though
less informative) graph appearance. By default the grid lines are shown in `lightgrey`. The `ticks_angle` rotates the
tick labels and is measured relative to the axis (between -90 and 90): 0 keeps the text parallel to the axis and 90
or -90 stands it perpendicular, positive being clockwise. By default (`nothing`) the labels are horizontal, which is
the readable orientation for numbers regardless of the axis direction. The titles of the annotations next to the tick
labels (in a bars graph) follow a set `ticks_angle`. By default, a title below an annotation stands up, so the titles
of neighbouring annotations don't overlap.

The `ticks_font` is the font of the tick labels. A small digit between the powers of 10 of a log scale is 3/4 of its
size.

If `title` is specified, it will be shown next to the axis, in the `title_font`. However, in some cases the correct
title depends on the data set, so you can override this in the data.
"""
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

"""
Styles of drawing a line

  - `SolidLine` draws a solid line (the default).

  - `DashLine` draws a dashed line.

  - `DotLine` draws a dotted line.

  - `DashDotLine` draws a dash-dotted line.
"""
@enum LineStyle SolidLine DashLine DotLine DashDotLine

"""
    @kwdef mutable struct LineConfiguration <: Validated
        width::Maybe{Float32} = nothing
        style::Maybe{LineStyle} = SolidLine
        is_filled::Bool = false
        color::Maybe{String} = nothing
    end

Configure a line in a graph.

If `style` is `nothing` no line is drawn. If `is_filled` then the region defined by the line (below it in a lines graph)
is filled. A line with no style and no filled is not drawn but can still be used to define a region (e.g., for a
[`BandsConfiguration`](@ref)).

By default, the `color` is chosen automatically.
"""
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

"""
    @kwdef mutable struct BandConfiguration <: Validated
        offset::Maybe{Float32} = nothing
        line::LineConfiguration = LineConfiguration()
    end

Configure a region of the graph defined by some band of values.

The `offset` specifies the band's defining line position. We allow up to three bands in a complete
[`BandsConfiguration`](@ref). A band exists only if its `offset` is specified, in which case the `line` specifies how to
render its defining line. The low and high bands are defined the region below and above their defining line's `offset`.
If both are defined, the middle band `offset` defines the center line of the band; the band can still be filled even if
this offset is not specified.
"""
@kwdef mutable struct BandConfiguration <: Validated
    offset::Maybe{Float32} = nothing
    line::LineConfiguration = LineConfiguration()
end

function visit_graph_parts(visitor::Function, part::BandConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(  # UNTESTED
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

"""
    @kwdef mutable struct BandsConfiguration <: Validated
        low::BandConfiguration = BandConfiguration(; line = LineConfiguration(; style = DotLine))
        middle::BandConfiguration = BandConfiguration()
        high::BandConfiguration = BandConfiguration(; line = LineConfiguration(; style = DashLine))
    end

Configure the partition of the graph up to three band regions. The `low` and `high` bands are for the "outer" regions
(so their lines are at their border, dotted and dashed by default) and the `middle` band is for the "inner" region
between them (so its line is inside it, solid by default).
"""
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

"""
    @kwdef mutable struct BandsData
        low_offset::Maybe{Float32} = nothing
        middle_offset::Maybe{Float32} = nothing
        high_offset::Maybe{Float32} = nothing
    end

Specify data for bands.
"""
@kwdef mutable struct BandsData
    low_offset::Maybe{Float32} = nothing
    middle_offset::Maybe{Float32} = nothing
    high_offset::Maybe{Float32} = nothing
end

function visit_graph_parts(visitor::Function, part::BandsData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

"""
A continuous colors palette, mapping numeric values to colors. We also allow specifying tuples instead of pairs to make
it easy to invoke the API from other languages such as Python which do not have the concept of a `Pair`.
"""
const ContinuousColors =
    Union{AbstractVector{<:Pair{<:Real, <:AbstractString}}, AbstractVector{<:Tuple{<:Real, <:AbstractString}}}

"""
A categorical colors palette, mapping string values to colors. An empty string color means the entity will not be shown
(as if it was masked or never included in the data). As a convenience, a named vector of strings can be specified
instead of a dictionary.

The legend lists the values in the order of the palette. A `Dict` has no order of its own, so use an `OrderedDict` (or a
named vector) to control it.
"""
const CategoricalColors = Union{AbstractDict{<:AbstractString, <:AbstractString}, NamedVector{<:AbstractString}}

# The palette as a dictionary, in the same order.
function categorical_colors_dict(palette::CategoricalColors)::AbstractDict{<:AbstractString, <:AbstractString}
    if palette isa NamedVector
        return OrderedDict(zip(keys(palette.dicts[1]), palette.array))
    else
        return palette
    end
end

"""
The color of the entities whose categorical value is empty, by default (see [`AutomaticColors`](@ref) and
[`categorical_palette`](@ref)). The `HSV` color scale of a computed palette holds only fully saturated colors, and this
isn't one of them.
"""
const EMPTY_CATEGORY_COLOR = "grey"

"""
    @kwdef struct AutomaticColors
        empty_color::Maybe{String} = EMPTY_CATEGORY_COLOR
    end

A marker for the `palette` of a [`ColorsConfiguration`](@ref) specifying that string color values are categorical keys
(rather than explicit color names), to be shown as separate series whose colors are picked automatically (the same way
colors are picked for any other series). This is the only way to have separate auto-colored series without specifying
the colors at all.

The entities whose value is empty are drawn in the `empty_color` instead. They take none of the automatic colors, keep
their hovers, and have no legend entry. If the `empty_color` is `nothing`, the value of a shown entity can't be empty.
"""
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

"""
    @kwdef mutable struct LegendConfiguration <: Validated
        show::Bool = false
        width::Maybe{Int} = nothing
        height::Maybe{Float32} = nothing
        column::Maybe{Int} = nothing
        order::Maybe{Float32} = nothing
        font::FontConfiguration = FontConfiguration(; size = 12)
        title_font::FontConfiguration = FontConfiguration(; size = 14, is_bold = true)
    end

Configure the legend (or color scale) of something shown in a graph. It is shown only if `show` is set. The other fields
control its place in the side panel to the right of the graph and its text, and can only be specified (or changed from
their defaults) if `show` is set.

The `width` is in pixels. By default it is computed from the legend's content. The `height` is a fraction of the
plot's height. A legend with a specified `height` isn't split into columns (see [`FigureConfiguration`](@ref)), so
Plotly scrolls the entries that don't fit. The `column` is the index of the side panel's column the legend is placed
in, where 1 is the column next to the plot. A legend split into columns takes this column and the ones after it. By
default the legends are packed into columns automatically.

The legends of a column are placed from the top by their `order`. By default this is 1 for a categorical legend, 2 for
a color scale and 3 for a legend of sizes, and legends of the same `order` keep the order of the graph's parts. For
example, an `order` of 0 places a legend at the top of its column, and 1.5 between the categorical legends and the color
scales.

The `font` is the font of the legend's entries (or of the color scale's tick labels), and the `title_font` is the font
of its title. A small digit between the powers of 10 of a log color scale is 3/4 of the `font`'s size.
"""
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

"""
    @kwdef mutable struct SizesConfiguration <: Validated
        fixed::Maybe{Float32} = nothing
        scale::ScaleConfiguration = ScaleConfiguration()
        smallest::Float32 = 6
        span::Float32 = 12
        legend::LegendConfiguration = LegendConfiguration()
        title::Maybe{String} = nothing
    end

Configure how to map sizes data to a size in pixels (1/96th of an inch). If `fixed` is specified, it is the size to be
used, the `scale` and `legend` must be left at their defaults, the `smallest` and `span` are not used, and no sizes data
may be specified.
Otherwise, sizes data must be specified. The `scale` maps the sizes data: values at most its `minimum` (or the minimal
value) are mapped to the `smallest` size in pixels, values at least its `maximum` (or the maximal value) are mapped to a
size with an additional `span` in pixels, and if `log_base` is set the log of the values (plus the `log_regularization`)
is used instead. The `percent` and `ticks_digits` of the `scale` do not apply to sizes and must be left unset.

If the `legend` is shown, it is to the side of the graph and shows some sizes and the values they stand for (it
requires sizes data, so it can't be combined with `fixed`). The entries are chosen as described in
[`sizes_legend_entries`](@ref SomeGraphs.Utilities.sizes_legend_entries). The legend takes its place in the side panel
(see [`FigureConfiguration`](@ref)). It is a Plotly legend, which can only draw a point up to 21 pixels, a border up to
10 pixels, and an edge up to 10 pixels; larger sizes are drawn at these limits (with the right labels).

If `title` is specified, it will be used when showing the legend. However, in some cases the correct title depends on
the data set, so you can override this in the data.
"""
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

"""
    @kwdef mutable struct ColorsConfiguration <: Validated
        palette::Maybe{Union{String, ContinuousColors, CategoricalColors, AutomaticColors}} = nothing
        fixed::Maybe{String} = nothing
        scale::ScaleConfiguration = ScaleConfiguration()
        legend::LegendConfiguration = LegendConfiguration()
        title::Maybe{String} = nothing
    end

Configure how to color some data. Supported combinations of configuration and data are:

| `fixed`    | `palette`                      | colors data | `scale`       | `legend.show` | Behavior         |
|:---------- |:------------------------------ |:----------- |:------------- |:------------- |:---------------- |
| color name | `nothing`                      | `nothing`   | Restricted(S) | `false`       | Named fixed (1)  |
| `nothing`  | `nothing`                      | `nothing`   | Restricted(S) | `false`       | Auto fixed (2)   |
| `nothing`  | `nothing`                      | str[]       | Restricted(S) | `false`       | Named data (3)   |
| `nothing`  | `nothing`                      | num[]       | Any           | Any           | Auto scale (4)   |
| `nothing`  | palette name                   | num[]       | Any           | Any           | Named scale (5)  |
| `nothing`  | (value::num, color::str)[]     | num[]       | Any           | Any           | Manual scale (6) |
| `nothing`  | Dict{value::str => color::str} | str[]       | Restricted(S) | Any           | Categorical (7)  |
| `nothing`  | `AutomaticColors()`            | str[]       | Restricted(S) | Any           | Automatic (8)    |

Any other combination of configuration is not allowed.

**Restricted Scale:** The `scale` can't specify `log_base`, `percent`, `minimum`, `maximum` as they make no sense in
this case.

**Named fixed (1):** All the data entities will be given the same `fixed` color.

**Auto fixed (2):** All the data entities will be given the same color, chosen automatically by Plotly.

**Named data (3):** The colors data contains explicit color names. An empty color name of a shown entity is a validation
error.

**Auto scale (4):** The colors data (transformed by the `scale`) will be shown in a color scale chosen by Plotly.

**Named scale (5):** The colors data (transformed by the `scale`) will be shown using the named standard Plotly
[color scale](https://plotly.com/python/builtin-colorscales/) (see [`NAMED_COLOR_SCALES`](@ref)).

**Manual scale (6):** The colors data (transformed by the `scale`) will be shown using the specified palette (whose
values will also be transformed by the `scale`). The values must be in non-decreasing order, and the overall range of
values must not be empty.

**Categorical (7):** The colors data contains valid value keys of the categorical colors dictionary. An empty value is
drawn in the color of the empty key of the dictionary.

**Automatic (8):** The colors data contains categorical keys, whose colors are picked automatically (see
[`AutomaticColors`](@ref)). An empty value is drawn in the `empty_color` of the `palette`. If it has none, an empty
value of a shown entity is a validation error.

If the `legend` is shown, categorical colors (cases 7 and 8 above) will be shown in a legend; numerical colors will be
shown in a color scale. Either takes its place in the side panel (see [`FigureConfiguration`](@ref)). A color scale is
half the plot's height by default.

A categorical legend has an entry per category of the shown entities, except the empty one, so it lists only what is
drawn. For annotations, its entries are in the order of the palette. A legend without entries isn't shown at all.

If `title` is specified, it will be used when showing the legend (whatever it is). However, in some cases the correct
title depends on the data set, so you can override this in the data.
"""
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

"""
If stacking elements, how to do so:

`StackValues` just adds the raw values on top of each other.

`StackFractions` normalizes the values so their sum is 1. This can be combined with setting the `percent` of the `scale`
of the relevant [`AxisConfiguration`](@ref) to display percents.
"""
@enum Stacking StackValues StackFractions

"""
    @kwdef mutable struct VectorValuesData
        vector::Maybe{Union{AbstractVector{<:Real}, AbstractVector{<:AbstractString}}} = nothing
        title::Maybe{String} = nothing
    end

A value per entity for one role of a graph (the X coordinates of points, their colors, the names of bars, ...), and
the title of these values (which becomes the axis title, the colors title, ...). A role that is not in use has no
`vector`. Whether string values are allowed depends on the role.
"""
@kwdef mutable struct VectorValuesData
    vector::Maybe{Union{AbstractVector{<:Real}, AbstractVector{<:AbstractString}}} = nothing
    title::Maybe{String} = nothing
end

function visit_graph_parts(visitor::Function, part::VectorValuesData, visited::Base.IdSet)::Nothing
    visit_graph_leaf(visitor, part, visited)
    return nothing
end

function VectorValuesData(vector::Union{AbstractVector{<:Real}, AbstractVector{<:AbstractString}})::VectorValuesData
    return VectorValuesData(; vector)
end

"""
    struct HoverFormat
        julia::Function
        javascript::String
        plotly::String
    end

How to show each value as hover text (see [`put_vector_data!`](@ref SomeGraphs.Sources.put_vector_data!)), in Julia and
in a browser. The `julia` function takes a value and returns its text. The `javascript` source is an expression whose
value is a JavaScript function giving the same text for the same value; it may use the functions of
[`NUMBER_TEXTS_JAVASCRIPT`](@ref). A hover built in Julia uses the `julia` function, and a hover built in a browser uses
the `javascript` one.

The `plotly` template is a fallback, for a browser which doesn't run our code. It is a Plotly hover template of the
value as Plotly holds it, written with the variable `value` (e.g., `%{value:.2f}`). Plotly holds the scaled value: `100`
times the value for a percent scale, and its exponent for a log scale. So the template matches the value only if the
format matches its scale (e.g., a percent format for a percent scale). Its numbers are formatted by Plotly, so they may
differ a little from the `julia` and `javascript` text.

A `HoverFormat` is callable: `hover_format(value)` is `hover_format.julia(value)`. The makers [`number_format`](@ref),
[`percent_format`](@ref), [`scientific_format`](@ref) and [`log_hover_format`](@ref) build all three from the same
parameters.
"""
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
    )::HoverFormat

A [`HoverFormat`](@ref) showing each value as its [`number_text`](@ref) with these keywords. Exactly one of `digits`
and `sigdigits` must be given, as in `round`. A fixed number of `digits` suits a linear scale, and `sigdigits` suits a
log scale. If `separated`, the digits are grouped by 3. The same holds for the other formats.
"""
function number_format(;
    digits::Maybe{Integer} = nothing,
    sigdigits::Maybe{Integer} = nothing,
    separated::Bool = true,
)::HoverFormat
    validate_text_digits(digits, sigdigits)
    return HoverFormat(
        value -> number_text(value; digits, sigdigits, separated),
        number_texts_javascript(
            "number_text(value, $(javascript_literal(digits)), $(javascript_literal(sigdigits)), $(separated))",
        ),
        plotly_number_template(digits, sigdigits),
    )
end

"""
    scientific_format(; digits::Integer, separated::Bool = true)::HoverFormat

A [`HoverFormat`](@ref) showing each value as its [`scientific_text`](@ref) with these keywords (e.g., `1.23e-02` for
`0.012345` with 2 digits).
"""
function scientific_format(; digits::Integer, separated::Bool = true)::HoverFormat
    validate_text_digits(digits, nothing)
    return HoverFormat(
        value -> scientific_text(value; digits, separated),
        number_texts_javascript("scientific_text(value, $(digits), $(separated))"),
        "%{value:.$(digits)e}",
    )
end

"""
    percent_format(;
        digits::Maybe{Integer} = nothing,
        sigdigits::Maybe{Integer} = nothing,
        separated::Bool = true,
    )::HoverFormat

A [`HoverFormat`](@ref) showing each value (a fraction) as its [`percent_text`](@ref) with these keywords (e.g., `25.0%`
for `0.25` with 1 digit, or `0.123%` for `0.00123` with 3 significant digits). This matches an axis whose
`scale.percent` is set.
"""
function percent_format(;
    digits::Maybe{Integer} = nothing,
    sigdigits::Maybe{Integer} = nothing,
    separated::Bool = true,
)::HoverFormat
    validate_text_digits(digits, sigdigits)
    return HoverFormat(
        value -> percent_text(value; digits, sigdigits, separated),
        number_texts_javascript(
            "percent_text(value, $(javascript_literal(digits)), $(javascript_literal(sigdigits)), $(separated))",
        ),
        plotly_number_template(digits, sigdigits) * "%",
    )
end

"""
    log_hover_format(hover_format::HoverFormat; log_base::Maybe{LogBase}, percent::Bool = false)::HoverFormat

A [`HoverFormat`](@ref) showing each value by the `hover_format`, followed by its exponent in the `log_base`, marked as
the ticks of a `Log2Base` axis are (e.g., `4.00 (\u20822.00)` for `4`, with a `Log2Base`). This matches an axis or a
color scale with this `log_base`. If `percent`, the exponent is of the percent (`100` times the value), as for an
axis whose `scale.percent` is set. The exponent has 2 digits after the decimal point. A value which isn't positive
has no exponent. Without a `log_base`, this is just the `hover_format`, so it may wrap any `HoverFormat`. With a
`log_base`, the `hover_format` must not already have an exponent.

Its `plotly` template is the exponent alone, since that is the value Plotly holds for a log scale.
"""
function log_hover_format(hover_format::HoverFormat; log_base::Maybe{LogBase}, percent::Bool = false)::HoverFormat
    if log_base === nothing
        return hover_format
    end
    if occursin(LOG_PLOTLY_TEMPLATE_REGEX, hover_format.plotly)
        throw(ArgumentError("the hover_format of a log_hover_format already has an exponent"))
    end
    base = log_base === Log2Base ? 2 : 10
    scale = percent ? 100 : 1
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

# The `plotly` template of a `log_hover_format` with a `log_base`, which only it has.
const LOG_PLOTLY_TEMPLATE_REGEX = r"^<sub>(2|10)</sub>%\{value:\.2f\}$"

"""
The [`HoverFormat`](@ref) of a value when no `hover_format` is given. A floating point value has 3 significant digits
(as by [`number_format`](@ref) with `sigdigits = 3`), and any other value is as Julia prints it. Its `javascript` and
`plotly` halves are those of floating point values, since a browser holds every number as one.
"""
const DEFAULT_HOVER_FORMAT = let float_format = number_format(; sigdigits = 3)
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
    return String[DEFAULT_HOVER_FORMAT(value) for value in value_per_entry]
end

"""
    @kwdef struct VectorHoverValues
        values::AbstractVector
        title::Maybe{String} = nothing
        hover_format::Maybe{HoverFormat} = nothing
    end

A line of the hover of each of some [`VectorEntitiesData`](@ref): its entry of the `values` as text, by the
`hover_format` (if any), prefixed by the `title` (if any) as `title: value`. Without a `hover_format`, a floating point
value has 3 significant digits, and any other value is as Julia prints it. The text is made when the figure is built,
so the line holds the `values` themselves.
"""
@kwdef struct VectorHoverValues
    values::AbstractVector
    title::Maybe{String} = nothing
    hover_format::Maybe{HoverFormat} = nothing
end

"""
A line of the hover of each of some [`VectorEntitiesData`](@ref): either the text of each entity, or
[`VectorHoverValues`](@ref) to show as text.
"""
const VectorHoverLine = Union{AbstractVector{<:AbstractString}, VectorHoverValues}

"""
    @kwdef struct MatrixHoverValues
        values::AbstractMatrix
        title::Maybe{String} = nothing
        hover_format::Maybe{HoverFormat} = nothing
    end

The [`VectorHoverValues`](@ref) of a matrix, a line of the hover of each of the cells of [`MatrixEntitiesData`](@ref).
"""
@kwdef struct MatrixHoverValues
    values::AbstractMatrix
    title::Maybe{String} = nothing
    hover_format::Maybe{HoverFormat} = nothing
end

"""
A line of the hover of each of the cells of [`MatrixEntitiesData`](@ref): either the text of each cell, or
[`MatrixHoverValues`](@ref) to show as text.
"""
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

"""
    @kwdef mutable struct VectorEntitiesData
        names::Maybe{AbstractVector{<:AbstractString}} = nothing
        hover_lines::Vector{VectorHoverLine} = VectorHoverLine[]
        mask::Maybe{Union{AbstractVector{Bool}, BitVector}} = nothing
        order::Maybe{AbstractVector{<:Integer}} = nothing
    end

The names, hovers, mask and order of one set of entities of a graph (the points of a points graph, the bars of a bars
graph, ...), shared by all the roles of these entities.

The `names` identify the entities. Where the graph has room to label them, they are shown as the tick labels of their
axis. They are also the first line of the hover of each entity, so the `hover_lines` are whatever you wish to say about
an entity *in addition* to its name. Each line is a [`VectorHoverLine`](@ref), with an entry per entity. They are joined
when the figure is built, in their order, and a line which the hover of an entity already has is not repeated. A put
adds a line (see [`add_hovers!`](@ref SomeGraphs.Sources.add_hovers!)). Hovers are only shown in interactive graphs (or
when saving an HTML file). Without any hover lines or names, an entity has no hover at all.

The name line of a hover is titled by the graph's configuration, as `title: name`. Entities which are laid out along an
axis of their own (the bars of a bars graph, the rows and columns of a heatmap) are titled by the title of that axis.
Points (of a scatter or of a distribution) are titled by the `points_title` of the graph's configuration. Without a
title, the name line is just the name.

The mask hides an arbitrary subset of the entities. Hidden entities are still part of the data: they take part in
whatever is computed from it (axis ranges, clustering), unless the relevant configuration says otherwise (see
`include_hidden` in [`ScaleConfiguration`](@ref)). They are just not drawn.

The `order` is a permutation of the entities. What it means depends on the graph: the order the points of a scatter
graph are drawn in, the order of the bars of a bars graph along the bar axis, or the layout of an axis of a heatmap. It
describes all the entities, hidden ones included. A graph which has no use for an order of some entities rejects it
rather than ignoring it.
"""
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

"""
    @kwdef mutable struct ArrangementData
        hclust::Maybe{Hclust} = nothing
        groups::VectorValuesData = VectorValuesData()
        subgroups::VectorValuesData = VectorValuesData()
        order_by::VectorValuesData = VectorValuesData()
        arrange_by::Maybe{AbstractMatrix{<:Real}} = nothing
    end

The inputs to arranging the entries of one axis of a heatmap, other than the `order` of its entities: a clustering
tree, the groups of the entries, the values to order them by, and the matrix to cluster them by.

By default, if reordering the entries, this is based on the `entries.matrix` of the graph, as its colors show it. If
the colors `scale` has a `log_base`, the entries are reordered by the log (in that base) of each value plus the
`log_regularization`. This way, entries which look alike are placed near each other.

You can override this by specifying an `arrange_by` matrix, which is used as is. Only the reordered dimension needs to
match the `entries.matrix` (the rows `arrange_by` must have the same number of rows, and the columns `arrange_by` the
same number of columns); the other dimension holds whatever features you want to cluster by, and need not match. For
efficiency the rows `arrange_by` matrix should be in row-major layout, but that's not critical. For example, to reorder
the entries of a log-scaled matrix by its linear values, specify the `entries.matrix` itself as the `arrange_by`.

Alternatively you can give the tree of the entries as an `hclust`, and/or the `order` of the entities; see
`HeatmapSideConfiguration` for how they take part in the layout.

If `groups` values (numbers or strings, one per entry) are specified, then a gap can be added between entries of
different groups. Groups can also be used to constrain the computed clustering. The `subgroups` are a second, finer
level of grouping nested in the groups. Neither has a title.

The `order_by` values (numbers, one per entry) give the order of the entities instead of their `order`. The entries
are ordered by ascending value, and entries with the same value keep their order. Specifying both `order_by` and the
`order` of the entities is an error. The `order_by` has no title.

The `arrange_by` matrix and the `order_by` values do different things. The matrix holds the features the entries are
clustered by, so it decides which entries end up next to each other. The values say where the entries should go. When
the side is clustered, the tree is built from the matrix, and then its branches are reordered to be as close as
possible to the `order_by` order. Otherwise the `order_by` order is the final order. The matrix then only shapes the
tree built around that order (an `OrderTree`), if there is one.
"""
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

"""
    struct SidePlacement
        order::AbstractVector{<:Integer}
        hclust::Maybe{Hclust}
    end

Where the entries of one side of a heatmap were put: their final `order`, and the tree they were put by, if one was
needed.

  - `order` is the order of the entries of the data, that is, the index of the original entry shown at each position.
    This is always a permutation of `1:n_entries`, which for a side that isn't reordered at all is the identity.
  - `hclust` is the tree of the entries, or `nothing` if no tree was needed (see `TreeSource`).

These describe the order of the data, not the order it is displayed in; applying the `origin` is up to whoever shows
the graph, as is skipping the hidden entries (the order and the tree include them).
"""
struct SidePlacement
    order::AbstractVector{<:Integer}
    hclust::Maybe{Hclust}
end

function visit_graph_parts(visitor::Function, part::SidePlacement, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

"""
    @kwdef mutable struct MatrixValuesData
        matrix::Maybe{AbstractMatrix{<:Real}} = nothing
        title::Maybe{String} = nothing
    end

A value per row per column of a graph (the entries of a heatmap), and the title of these values (which becomes the
colors title).
"""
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

"""
    @kwdef mutable struct MatrixEntitiesData
        hover_lines::Vector{MatrixHoverLine} = MatrixHoverLine[]
    end

The hovers of the entities of a graph which are arranged in rows and columns (the cells of a heatmap). Each line is a
[`MatrixHoverLine`](@ref), with an entry per cell. They are joined as the lines of [`VectorEntitiesData`](@ref) are.
Hovers are only shown in interactive graphs (or when saving an HTML file).

There's no mask here, unlike [`VectorEntitiesData`](@ref). A cell always occupies the slot of its row and its column, so
there's nothing to hide; to drop a cell, hide its whole row or column.
"""
@kwdef mutable struct MatrixEntitiesData
    hover_lines::Vector{MatrixHoverLine} = MatrixHoverLine[]
end

function visit_graph_parts(visitor::Function, part::MatrixEntitiesData, visited::Base.IdSet)::Nothing
    visit_graph_leaf(visitor, part, visited)
    return nothing
end

"""
    @kwdef mutable struct AnnotationData <: Validated
        values::VectorValuesData = VectorValuesData()
        colors::ColorsConfiguration = ColorsConfiguration()
        is_shown::Bool = true
    end

An annotation to attach to an axis. This applies to discrete axes (bars axis for a [`BarsGraph`](@ref
SomeGraphs.Bars.BarsGraph) or the rows and/or columns of a `HeatmapGraph`). The `values` are required, one per entry of
the axis. Hovering an annotation shows the hovers of the axis entries, as hovering the entries does. Putting the
`values` through the annotation's view (e.g. [`put_vector_data!`](@ref SomeGraphs.Sources.put_vector_data!) into
[`rows_annotations_colors_vector_fields`](@ref SomeGraphs.Sources.rows_annotations_colors_vector_fields)) adds a line
of the value to these hovers. Setting the `values`
directly adds no such line. An annotation which is not `is_shown` is left out of the graph, and gives up its place in
the row of annotations.

The title of the annotation is the title of the `values`, falling back to the title of the `colors`. It names the
annotation next to the axis, and titles its legend or color scale.

The `colors` configuration is part of the data, because the color of annotations (in particular, categorical ones) is
tightly coupled with the data.

!!! note

    If you want to show the color scale of some annotation(s) using `legend.show`, keep in mind Plotly places a limit of
    at most two color scales in a graph, because "reasons".
"""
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

"""
    @kwdef mutable struct AnnotationSize <: Validated
        size::Int = 16
        gap::Int = 2
    end

Specify the sizes of annotations shown to the side of an axis, with a gap between each other and the graph itself, in
pixels. By default, an annotation is as tall as its title (a 12 pixels font with 2 pixels of padding on each side), and
the gap is a hairline, so the annotations read as one block.
"""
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

"""
    @kwdef mutable struct SubGraphsConfiguration <: Validated
        separate::Bool = false
        gap::Int = 10
        minimal_size::Int = 10
    end

Specify whether the parts of a graph (e.g., its series or distributions) are shown in `separate` sub-graphs, next to
each other. If so, the `gap` between the sub-graphs is in pixels; if zero, they are adjacent. Each sub-graph is at least
`minimal_size` pixels along the axis they are laid out on. That is, the least net data area along that axis (see
[`FigureConfiguration`](@ref)) is at least the number of sub-graphs times the `minimal_size`. If not `separate`, the
`gap` and `minimal_size` must be left at their defaults.
"""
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
