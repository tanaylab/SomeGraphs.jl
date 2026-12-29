"""
The bodies of the schema's `validate_graph`, `compile_graph` and `render_graph` (see
[`validate_graph`](@ref SomeGraphs.SomeGraphsSchema.validate_graph),
[`compile_graph`](@ref SomeGraphs.SomeGraphsSchema.compile_graph) and
[`render_graph`](@ref SomeGraphs.SomeGraphsSchema.render_graph)). A validation, a compile, and a static drawing, go
through the export page of SomeGraphs.js (see [`SomeGraphs.ExportDriver`](@ref)), which starts a headless Chrome, which
is slow the first time. A compile gives a [`GraphFigure`](@ref), and a render gives a [`Drawing`](@ref). This module
has no functions of its own.
"""
module Images

import Base64
import JSON
import PlotlyBase

using ..Common
using ..ExportDriver

import ..SomeGraphsSchema
import ..SomeGraphsSchema.compile_graph_body
import ..SomeGraphsSchema.render_graph_body
import ..SomeGraphsSchema.validate_graph_body
import ..Validations.Maybe

# The body of the schema's `validate_graph`.
Base.@nospecializeinfer function validate_graph_body(@nospecialize(graph::SomeGraphsSchema.Graph))::Nothing
    export_call("validate", Any[JSON.JSONText(page_message(graph))])
    return nothing
end

# The body of the schema's `compile_graph`: a `GraphFigure`.
Base.@nospecializeinfer function compile_graph_body(
    @nospecialize(graph::SomeGraphsSchema.Graph);
    size::SomeGraphsSchema.MaybePixelSize = SomeGraphsSchema.MaybePixelSize(),
)::GraphFigure
    reply = export_call("compile", Any[JSON.JSONText(page_message(graph)), size_options(size)])
    return compiled_figure(reply, Common.graph_kind_name(graph))  # NOJET
end

# The figure of a graph of the `graph_kind` from the `reply` of the export page's `compile`: the JSON text of its
# figure, and the text of the page message of its sizes.
function compiled_figure(reply::AbstractDict, graph_kind::AbstractString)::GraphFigure
    return GraphFigure(;
        figure = JSON.parse(PlotlyBase.Plot, reply["figure"]),
        sizes = page_message_sizes(reply["sizes"]),
        graph_kind,
    )
end

# The body of the schema's `render_graph`: a `Drawing`. In a notebook, rendering an HTML page or a PDF also renders the
# graph's PNG, which the notebook shows where the page or the PDF doesn't show (see `show_drawing`).
Base.@nospecializeinfer function render_graph_body(
    @nospecialize(graph::SomeGraphsSchema.Graph);
    format::SomeGraphsSchema.DrawingFormat,
    size::SomeGraphsSchema.MaybePixelSize = SomeGraphsSchema.MaybePixelSize(),
)::Drawing
    return Common.rendered_drawing(graph, format, size, nothing, Common.is_in_notebook())
end

Base.@nospecializeinfer function Common.rendered_drawing(
    @nospecialize(graph::SomeGraphsSchema.Graph),
    format::SomeGraphsSchema.DrawingFormat,
    size::SomeGraphsSchema.MaybePixelSize,
    base_path::Maybe{AbstractString},
    is_shown::Bool,
)::Drawing
    graph_kind = Common.graph_kind_name(graph)
    if format == SomeGraphsSchema.HtmlFormat || format == SomeGraphsSchema.StandaloneHtmlFormat
        for dimension in (:width, :height)
            given_length = getfield(size, dimension)
            if given_length !== nothing
                throw(
                    ArgumentError(
                        "can't specify the $(dimension) of the size of an HTML render: $(given_length)\n" *
                        "(the page lays out the graph at each size it is shown at)",
                    ),
                )
            end
        end
        standalone = format == SomeGraphsSchema.StandaloneHtmlFormat
        content, notebook_page = Common.graph_pages(graph, standalone, base_path, is_shown)
        notebook_png = if is_shown
            Common.rendered_drawing(graph, SomeGraphsSchema.PngFormat, size, nothing, false)
        else
            nothing
        end
        return Drawing(;
            format,
            content,
            sizes = nothing,
            graph_kind,
            _notebook_png = notebook_png,
            _notebook_page = notebook_page,
        )
    end
    reply = render_reply(graph, format, size)
    content = format == SomeGraphsSchema.SvgFormat ? reply["content"] : Base64.base64decode(reply["content"])
    notebook_png = if is_shown && format == SomeGraphsSchema.PdfFormat
        Common.rendered_drawing(graph, SomeGraphsSchema.PngFormat, size, nothing, false)
    else
        nothing
    end
    return Drawing(;
        format,
        content,
        sizes = page_message_sizes(reply["sizes"]),
        graph_kind,
        _notebook_png = notebook_png,
    )
end

# The reply of the export page's `render_graph` of a `graph` in a static `format`, at a `size` (see
# `compile_graph`). The page draws each length which neither the `size` nor the graph's configuration gives at
# Plotly's default.
Base.@nospecializeinfer function render_reply(
    @nospecialize(graph::SomeGraphsSchema.Graph),
    format::SomeGraphsSchema.DrawingFormat,
    size::SomeGraphsSchema.MaybePixelSize,
)::Any
    return export_call("render_graph", Any[JSON.JSONText(page_message(graph)), string(format), size_options(size)])
end

# The options of the export page for a `size` (see `compile_graph`): each given length.
function size_options(size::SomeGraphsSchema.MaybePixelSize)::Dict{String, Any}
    options = Dict{String, Any}()
    for dimension in (:width, :height)
        given_length = getfield(size, dimension)
        if given_length !== nothing
            options[string(dimension)] = given_length
        end
    end
    return options
end

# The sizes of a drawing, from the text of their page message (see `page_message`).
function page_message_sizes(text::AbstractString)::SomeGraphsSchema.GraphSizes
    parsed = JSON.parse(text)
    buffers = Vector{UInt8}[Base64.base64decode(buffer) for buffer in parsed["buffers"]]
    message = JSON.json(parsed["message"])
    return SomeGraphsSchema.from_wire(SomeGraphsSchema.GraphSizes, message, buffers; name = "sizes")
end

# The text of the page message of a graph, as SomeGraphs.js's `page_message` writes it: the JSON of its wire form, and
# its binary buffers in base64. Each `<` is written as its JSON escape, so the text can be in a script element.
Base.@nospecializeinfer function page_message(@nospecialize(graph::SomeGraphsSchema.Graph))::String
    message, buffers = SomeGraphsSchema.to_wire(graph; name = "graph")
    return page_message(message, buffers)
end

# The text of the page message of a value, from the JSON `message` of its wire form and its binary `buffers`.
function page_message(message::AbstractString, buffers::AbstractVector{<:AbstractVector{UInt8}})::String
    buffers_json = join(("\"$(Base64.base64encode(buffer))\"" for buffer in buffers), ",")
    return replace("{\"message\":$(message),\"buffers\":[$(buffers_json)]}", "<" => "\\u003c")
end

end  # module
