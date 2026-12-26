"""
Render a graph (see [`render_graph`](@ref) and [`graph_to_image`](@ref)). A static drawing goes through the export page
of SomeGraphs.js (see [`SomeGraphs.ExportDriver`](@ref)). This module has no functions of its own.
"""
module Images

import Base64
import JSON

using ..Common
using ..ExportDriver
using ..SchemaConverter

import ..Common.AnyGraph
import ..SomeGraphsSchema
import ..Validations.Maybe

# The drawing format of the export page, by the format of an image.
const DRAWING_FORMAT_PER_IMAGE_FORMAT = Dict{String, SomeGraphsSchema.DrawingFormat}(
    "svg" => SomeGraphsSchema.SvgFormat,
    "png" => SomeGraphsSchema.PngFormat,
    "pdf" => SomeGraphsSchema.PdfFormat,
)

Base.@nospecializeinfer function Common.graph_to_image(
    @nospecialize(graph::AnyGraph);
    format::AbstractString,
)::Vector{UInt8}
    drawing_format = get(DRAWING_FORMAT_PER_IMAGE_FORMAT, format, nothing)
    if drawing_format === nothing
        throw(ArgumentError("an image format which isn't svg, png or pdf: $(format)"))
    end
    reply = render_reply(graph, drawing_format, SomeGraphsSchema.MaybePixelSize())
    if format == "svg"
        return Vector{UInt8}(reply["content"])
    else
        return Base64.base64decode(reply["content"])
    end
end

Base.@nospecializeinfer function Common.render_graph(
    @nospecialize(graph::AnyGraph);
    format::SomeGraphsSchema.DrawingFormat,
    size::SomeGraphsSchema.MaybePixelSize = SomeGraphsSchema.MaybePixelSize(),
)::Drawing
    return Common.rendered_drawing(graph, format, size, nothing, Common.is_in_notebook())
end

Base.@nospecializeinfer function Common.rendered_drawing(
    @nospecialize(graph::AnyGraph),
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
    @nospecialize(graph::AnyGraph),
    format::SomeGraphsSchema.DrawingFormat,
    size::SomeGraphsSchema.MaybePixelSize,
)::Any
    size_options = Dict{String, Any}()
    for dimension in (:width, :height)
        given_length = getfield(size, dimension)
        if given_length !== nothing
            size_options[string(dimension)] = given_length
        end
    end
    return export_call("render_graph", Any[JSON.JSONText(page_message(graph)), string(format), size_options])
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
Base.@nospecializeinfer function page_message(@nospecialize(graph::AnyGraph))::String
    message, buffers = SomeGraphsSchema.to_wire(schema_graph(graph); name = "graph")
    return page_message(message, buffers)
end

# The text of the page message of a value, from the JSON `message` of its wire form and its binary `buffers`.
function page_message(message::AbstractString, buffers::AbstractVector{<:AbstractVector{UInt8}})::String
    buffers_json = join(("\"$(Base64.base64encode(buffer))\"" for buffer in buffers), ",")
    return replace("{\"message\":$(message),\"buffers\":[$(buffers_json)]}", "<" => "\\u003c")
end

end  # module
