"""
The bodies of the schema's `validate_graph`, `compile_graph` and `render_graph` (see
[`validate_graph`](@ref SomeGraphs.SomeGraphsSchema.validate_graph),
[`compile_graph`](@ref SomeGraphs.SomeGraphsSchema.compile_graph) and
[`render_graph`](@ref SomeGraphs.SomeGraphsSchema.render_graph)). A validation, a compile, and a static drawing, go
through the export page of SomeGraphs.js (see [`SomeGraphs.ExportDriver`](@ref)), which starts a headless Chrome, which
is slow the first time. A compile gives a [`GraphFigure`](@ref), and a render gives a [`Drawing`](@ref). This module
also renders a figure ([`render_figure`](@ref)), places a heatmap ([`graph_placement`](@ref)), and writes the message
of a page ([`page_message`](@ref)).
"""
module Images

export graph_placement
export page_message
export render_figure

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
    export_call("validate", Any[JSON.JSONText(graph_page_message(graph))])
    return nothing
end

# The body of the schema's `compile_graph`: a `GraphFigure`.
Base.@nospecializeinfer function compile_graph_body(
    @nospecialize(graph::SomeGraphsSchema.Graph);
    size::SomeGraphsSchema.MaybePixelSize = SomeGraphsSchema.MaybePixelSize(),
)::GraphFigure
    reply = export_call("compile", Any[JSON.JSONText(graph_page_message(graph)), size_options(size)])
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
    return export_call(
        "render_graph",
        Any[JSON.JSONText(graph_page_message(graph)), string(format), size_options(size)],
    )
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

# The text of the page message of a graph (see `page_message`).
Base.@nospecializeinfer function graph_page_message(@nospecialize(graph::SomeGraphsSchema.Graph))::String
    return page_message(SomeGraphsSchema.to_wire(graph; name = "graph"))
end

"""
    page_message(wire::Tuple{AbstractString, AbstractVector{<:AbstractVector{UInt8}}})::String

The text of the message of a page, `{"message": <wire JSON>, "buffers": [<base64>, ...]}`, from the `wire` form of a
value, which [`to_wire`](@ref SomeGraphs.SomeGraphsSchema.to_wire) returns: the JSON of the value, as is, and its binary
buffers, in base64. Each `<` is written as its JSON escape (a backslash, then `u003c`), so the text can be in a script
element.
"""
function page_message(wire::Tuple{AbstractString, AbstractVector{<:AbstractVector{UInt8}}})::String
    message, buffers = wire
    buffers_json = join(("\"$(Base64.base64encode(buffer))\"" for buffer in buffers), ",")
    return replace("{\"message\":$(message),\"buffers\":[$(buffers_json)]}", "<" => "\\u003c")
end

"""
    render_figure(figure::GraphFigure; format::DrawingFormat)::Drawing

Render the `figure` as a static drawing, at its own size (the `figure` of its `sizes`), as Plotly exports it. The
`format` is a PNG, an SVG or a PDF. The drawing's texts are in the fonts which the figure's `layout.meta` lists (see
[`compile_graph`](@ref SomeGraphs.SomeGraphsSchema.compile_graph)). A PNG and an SVG hold where the graph's data is
drawn. Throws an `ArgumentError` for an HTML format, since HTML renders only from a graph.
"""
function render_figure(figure::GraphFigure; format::SomeGraphsSchema.DrawingFormat)::Drawing
    if format == SomeGraphsSchema.HtmlFormat || format == SomeGraphsSchema.StandaloneHtmlFormat
        throw(ArgumentError("can't render a figure as HTML: $(format)\n(HTML renders only from a graph)"))
    end
    sizes_message = page_message(SomeGraphsSchema.to_wire(figure.sizes; name = "sizes"))
    reply = export_call("render_figure", Any[figure_to_json(figure), string(format), sizes_message])
    content = format == SomeGraphsSchema.SvgFormat ? reply["content"] : Base64.base64decode(reply["content"])
    return Drawing(; format, content, sizes = figure.sizes, graph_kind = figure.graph_kind)
end

"""
    graph_placement(graph::HeatmapGraph)::HeatmapGraphPlacement

The computed placement of the rows and the columns of the heatmap `graph`: for each side, the final (1-based) order of
its entries, and the tree they were placed by, if one was needed (see
[`side_placement`](@ref SomeGraphs.SomeGraphsSchema.side_placement)).
"""
function graph_placement(graph::SomeGraphsSchema.HeatmapGraph)::SomeGraphsSchema.HeatmapGraphPlacement
    reply = export_call("place_heatmap", Any[JSON.JSONText(graph_page_message(graph))])
    return SomeGraphsSchema.page_message_value(reply["placement"], SomeGraphsSchema.HeatmapGraphPlacement, "placement")
end

end  # module
