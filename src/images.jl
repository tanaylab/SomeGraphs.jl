"""
Render a graph as a static image (see [`graph_to_image`](@ref)), through the export page of SomeGraphs.js (see
[`SomeGraphs.ExportDriver`](@ref)). This module has no functions of its own.
"""
module Images

import Base64
import JSON

using ..Common
using ..ExportDriver
using ..SchemaConverter

import ..Common.AnyGraph
import ..SomeGraphsSchema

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
    # The page draws each length which the graph's figure doesn't fix at Plotly's default.
    size = Dict{String, Any}()
    reply = export_call("render_graph", Any[JSON.JSONText(page_message(graph)), string(drawing_format), size])
    if format == "svg"
        return Vector{UInt8}(reply["content"])
    else
        return Base64.base64decode(reply["content"])
    end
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
