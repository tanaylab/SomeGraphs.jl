"""
Render a graph as an HTML page (see [`graph_to_html`](@ref)), by filling a page template of SomeGraphs.js (see "Pages"
in its usage page). This module has no functions of its own.
"""
module Pages

import Base64
import JSON

using ..Common
using ..SchemaConverter

import ..Common.AnyGraph
import ..ExportDriver.export_call
import ..ExportDriver.plotly_js_path
import ..Images.page_message
import ..SomeGraphsSchema
import ..Validations.Maybe

# The directory of the page templates of SomeGraphs.js.
const PAGES_DIRECTORY = joinpath(dirname(@__DIR__), "vendored", "pages")

# The classic-script bundle of SomeGraphs.js, which a standalone page holds.
const BUNDLE_PATH = joinpath(dirname(@__DIR__), "vendored", "export", "somegraphs.iife.js")

# The PDF code of SomeGraphs.js, which a standalone page holds.
const PDF_PATH = joinpath(dirname(@__DIR__), "vendored", "export", "somegraphs.pdf.js")

# The subsetter code of SomeGraphs.js (the subsetter of fonts and the WOFF2 decoder), which a standalone page holds.
const SUBSET_PATH = joinpath(dirname(@__DIR__), "vendored", "export", "somegraphs.subset.js")

include_dependency(joinpath(PAGES_DIRECTORY, "somegraphs.small.html"))
include_dependency(joinpath(PAGES_DIRECTORY, "somegraphs.standalone.html"))

# The template of a small page, which loads plotly.js and the bundle from the internet.
const SMALL_TEMPLATE = read(joinpath(PAGES_DIRECTORY, "somegraphs.small.html"), String)

# The template of a standalone page, which holds plotly.js, the bundle, the PDF code and the subsetter code. It holds
# the bundle's integrity.
const STANDALONE_TEMPLATE = read(joinpath(PAGES_DIRECTORY, "somegraphs.standalone.html"), String)

# The escapes of the characters which JavaScript's `JSON.stringify` writes by a short escape.
const JSON_ESCAPES = Dict{Char, String}(
    '"' => "\\\"",
    '\\' => "\\\\",
    '\b' => "\\b",
    '\f' => "\\f",
    '\n' => "\\n",
    '\r' => "\\r",
    '\t' => "\\t",
)

Base.@nospecializeinfer function Common.graph_to_html(
    @nospecialize(graph::AnyGraph);
    standalone::Bool = false,
    base_path::Maybe{AbstractString} = nothing,
)::String
    converted_graph = schema_graph(graph)
    message, buffers = SomeGraphsSchema.to_wire(converted_graph; name = "graph")
    graph_message = page_message(message, buffers)
    placement_message = graph_placement_message(converted_graph, graph_message)
    if standalone
        plotly = read(plotly_js_path(), String)
        bundle = read(BUNDLE_PATH, String)
        pdf = read(PDF_PATH, String)
        subset = read(SUBSET_PATH, String)
        return page_html(
            STANDALONE_TEMPLATE,
            converted_graph,
            graph_message;
            placement_message,
            base_path,
            plotly,
            bundle,
            pdf,
            subset,
        )
    else
        return page_html(SMALL_TEMPLATE, converted_graph, graph_message; placement_message, base_path)
    end
end

# The page message of the placement of a heatmap `graph` of the schema, from the export page's `place_heatmap` call of
# its `graph_message`, or `nothing` for a graph of another kind.
Base.@nospecializeinfer function graph_placement_message(
    @nospecialize(graph::SomeGraphsSchema.Graph),
    graph_message::AbstractString,
)::Maybe{String}
    if graph isa SomeGraphsSchema.HeatmapGraph
        return export_call("place_heatmap", Any[JSON.JSONText(graph_message)])["placement"]
    else
        return nothing
    end
end

# The text of a page of a `graph` of the schema, which fills the `template` (see "Pages" in the usage page of
# SomeGraphs.js). Each placeholder is replaced by its value, as plain text. The page holds the `graph_message` (see
# `page_message`), and the `placement_message` of a heatmap graph, if given. A page given the texts of `plotly`, the
# `bundle`, the `pdf` code and the `subset` code is standalone. It holds them, and the bytes of the fonts which the
# graph uses, from the `fonts_bytes` by their URLs.
Base.@nospecializeinfer function page_html(
    template::AbstractString,
    @nospecialize(graph::SomeGraphsSchema.Graph),
    graph_message::AbstractString;
    placement_message::Maybe{AbstractString} = nothing,
    title::Maybe{AbstractString} = nothing,
    base_path::Maybe{AbstractString} = nothing,
    plotly::Maybe{AbstractString} = nothing,
    bundle::Maybe{AbstractString} = nothing,
    pdf::Maybe{AbstractString} = nothing,
    subset::Maybe{AbstractString} = nothing,
    fonts_bytes::AbstractDict = Dict{String, Vector{UInt8}}(),
)::String
    replacements = Pair{String, String}[
        "<!--SOMEGRAPHS_TITLE-->" => title === nothing ? "" : html_text(title),
        "<!--SOMEGRAPHS_BASE_PATH-->" => base_path === nothing ? "null" : script_text(json_string(base_path)),
        "<!--SOMEGRAPHS_GRAPH-->" => graph_message,
        "<!--SOMEGRAPHS_PLACEMENT-->" => something(placement_message, "null"),
    ]
    if plotly !== nothing && bundle !== nothing && pdf !== nothing && subset !== nothing
        push!(replacements, "<!--SOMEGRAPHS_PLOTLY-->" => plotly)
        push!(replacements, "<!--SOMEGRAPHS_BUNDLE-->" => bundle)
        push!(replacements, "<!--SOMEGRAPHS_PDF-->" => pdf)
        push!(replacements, "<!--SOMEGRAPHS_SUBSET-->" => subset)
        # `fonts_text` specializes on the graph, so the workload compiles it for each kind of graph.
        fonts = Core.invokelatest(fonts_text, graph, fonts_bytes)::String  # NOFLOSS
        push!(replacements, "<!--SOMEGRAPHS_FONTS-->" => fonts)
    end
    return replace(template, replacements...)
end

# The fonts text of a standalone page: the bytes of each font which the `graph` bundles and its texts use, in base64,
# by the font's URL. The fonts are in the order the graph bundles them, each URL once. The texts use the regular face
# (the hover labels are in it), and the face of each `FontConfiguration` of the graph's configuration. It specializes on
# the graph, so reading its fields is just a field access.
function fonts_text(graph::SomeGraphsSchema.Graph, fonts_bytes::AbstractDict)::String  # NOFLOSS
    faces = Set{Tuple{Bool, Bool}}([(false, false)])
    add_used_faces!(faces, graph.configuration)
    urls = Set{String}()
    entries = String[]
    for font in graph.configuration.figure.fonts
        # The fonts are an abstract vector, so the type of each `font` isn't known.
        url = font.url::String
        if (font.is_bold, font.is_italic) in faces && !(url in urls)
            push!(urls, url)
            push!(entries, "$(json_string(url)):$(json_string(Base64.base64encode(fonts_bytes[url])))")
        end
    end
    return script_text("{$(join(entries, ","))}")
end

# Add the face (whether it is bold, and whether it is italic) of each `FontConfiguration` in a `value` of the schema to
# the `faces`.
Base.@nospecializeinfer function add_used_faces!(faces::Set{Tuple{Bool, Bool}}, @nospecialize(value::Any))::Nothing
    if value isa SomeGraphsSchema.FontConfiguration
        push!(faces, (value.is_bold, value.is_italic))
    elseif value isa AbstractVector
        if !(value isa AbstractVector{<:Union{Nothing, Real, AbstractString}})
            for element in value
                add_used_faces!(faces, element)
            end
        end
    elseif isstructtype(typeof(value)) && parentmodule(typeof(value)) === SomeGraphsSchema
        for name in fieldnames(typeof(value))
            add_used_faces!(faces, getfield(value, name))
        end
    end
    return nothing
end

# The JSON text of a string, as JavaScript's `JSON.stringify` writes it: `"`, `\` and the control characters are
# escaped, and every other character is as it is.
function json_string(text::AbstractString)::String
    io = IOBuffer()
    print(io, '"')
    for character in text
        escape = get(JSON_ESCAPES, character, nothing)
        if escape !== nothing
            print(io, escape)
        elseif character < ' '
            print(io, "\\u", string(UInt32(character); base = 16, pad = 4))
        else
            print(io, character)
        end
    end
    print(io, '"')
    return String(take!(io))
end

# A JSON text which can be in a script element: each `<` is written as its JSON escape.
function script_text(json_text::AbstractString)::String
    return replace(json_text, "<" => "\\u003c")
end

# A text which can be in an HTML element: `&`, `<` and `>` are written as their entities.
function html_text(text::AbstractString)::String
    return replace(text, "&" => "&amp;", "<" => "&lt;", ">" => "&gt;")
end

end  # module
