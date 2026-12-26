"""
Render a graph as an HTML page (see [`graph_to_html`](@ref)), by filling a page template of SomeGraphs.js (see "Pages"
in its usage page). Show an HTML or a PDF drawing, or some [`Drawings`](@ref), in a notebook (see [`show_graph`](@ref)),
by filling the notebook templates of SomeGraphs.js. This module has no functions of its own.
"""
module Pages

import Base64
import JSON
import SHA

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

include_dependency(joinpath(PAGES_DIRECTORY, "somegraphs.notebook_image.html"))
include_dependency(joinpath(PAGES_DIRECTORY, "somegraphs.notebook_page.html"))
include_dependency(joinpath(PAGES_DIRECTORY, "somegraphs.notebook_part.html"))
include_dependency(joinpath(PAGES_DIRECTORY, "somegraphs.notebook_pdf.html"))

# The template of the notebook output of a PNG or an SVG drawing, as an image.
const NOTEBOOK_IMAGE_TEMPLATE = read(joinpath(PAGES_DIRECTORY, "somegraphs.notebook_image.html"), String)

# The template of the notebook output of an HTML drawing: its PNG, and its page in an iframe.
const NOTEBOOK_PAGE_TEMPLATE = read(joinpath(PAGES_DIRECTORY, "somegraphs.notebook_page.html"), String)

# The template of the notebook output of a PDF drawing: its PNG, and the PDF in an iframe.
const NOTEBOOK_PDF_TEMPLATE = read(joinpath(PAGES_DIRECTORY, "somegraphs.notebook_pdf.html"), String)

# The part which the page of a notebook output holds at the start of its body. It shows the output's PNG until the
# graph draws.
const NOTEBOOK_PART_TEMPLATE = read(joinpath(PAGES_DIRECTORY, "somegraphs.notebook_part.html"), String)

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
    page, _ = Common.graph_pages(graph, standalone, base_path, false)
    return page
end

Base.@nospecializeinfer function Common.graph_pages(
    @nospecialize(graph::AnyGraph),
    standalone::Bool,
    base_path::Maybe{AbstractString},
    is_shown::Bool,
)::Tuple{String, Maybe{String}}
    converted_graph = schema_graph(graph)
    message, buffers = SomeGraphsSchema.to_wire(converted_graph; name = "graph")
    graph_message = page_message(message, buffers)
    placement_message = graph_placement_message(converted_graph, graph_message)
    if standalone
        template = STANDALONE_TEMPLATE
        scripts = (
            plotly = read(plotly_js_path(), String),
            bundle = read(BUNDLE_PATH, String),
            pdf = read(PDF_PATH, String),
            subset = read(SUBSET_PATH, String),
        )
    else
        template = SMALL_TEMPLATE
        scripts = NamedTuple()
    end
    page = page_html(template, converted_graph, graph_message; placement_message, base_path, scripts...)
    if is_shown
        notebook_page = page_html(
            template,
            converted_graph,
            graph_message;
            placement_message,
            notebook_part = NOTEBOOK_PART_TEMPLATE,
            base_path,
            scripts...,
        )
    else
        notebook_page = nothing
    end
    return (page, notebook_page)
end

function Base.showable(::MIME"text/html", drawing::Drawing)::Bool
    return drawing._notebook_png !== nothing
end

function Base.show(io::IO, ::MIME"text/html", drawing::Drawing)::Nothing
    @assert drawing._notebook_png !== nothing
    print(io, notebook_output(drawing))
    return nothing
end

function Base.showable(::MIME"text/html", drawings::Drawings)::Bool
    return all(has_notebook_output, drawings.vector)
end

function Base.show(io::IO, ::MIME"text/html", drawings::Drawings)::Nothing
    for drawing in drawings.vector
        print(io, notebook_output(drawing))
    end
    return nothing
end

# Whether a `drawing` has a notebook output. An HTML or a PDF drawing has one only if it was rendered in a notebook.
function has_notebook_output(drawing::Drawing)::Bool
    is_image = drawing.format == SomeGraphsSchema.PngFormat || drawing.format == SomeGraphsSchema.SvgFormat
    return is_image || drawing._notebook_png !== nothing
end

# The notebook output of a `drawing` (see "The notebook templates" in the usage page of SomeGraphs.js). A PNG or an SVG
# drawing is an image. A PDF drawing is its PNG, and the PDF in an iframe. An HTML drawing is its PNG, and its page in
# an iframe.
function notebook_output(drawing::Drawing)::String
    format = drawing.format
    if format == SomeGraphsSchema.PngFormat
        return notebook_image_output(drawing, "image/png")
    elseif format == SomeGraphsSchema.SvgFormat
        return notebook_image_output(drawing, "image/svg+xml")
    elseif format == SomeGraphsSchema.PdfFormat
        return notebook_pdf_output(drawing)
    else
        return notebook_page_output(drawing)
    end
end

# The notebook output of a PNG or an SVG `drawing`, as an image of a data URI of the `mime_type`.
function notebook_image_output(drawing::Drawing, mime_type::AbstractString)::String
    sizes = drawing.sizes
    @assert sizes !== nothing
    return replace(
        NOTEBOOK_IMAGE_TEMPLATE,
        "<!--SOMEGRAPHS_IMAGE-->" => data_uri(mime_type, drawing.content),
        "<!--SOMEGRAPHS_WIDTH-->" => string(sizes.figure.width),
        "<!--SOMEGRAPHS_HEIGHT-->" => string(sizes.figure.height),
    )
end

# The notebook output of a PDF `drawing` rendered in a notebook: its PNG, and the PDF in an iframe.
function notebook_pdf_output(drawing::Drawing)::String
    notebook_png = drawing._notebook_png
    @assert notebook_png !== nothing
    sizes = drawing.sizes
    @assert sizes !== nothing
    return replace(
        NOTEBOOK_PDF_TEMPLATE,
        "<!--SOMEGRAPHS_IMAGE-->" => data_uri("image/png", notebook_png.content),
        "<!--SOMEGRAPHS_BASE64-->" => Base64.base64encode(drawing.content),
        "<!--SOMEGRAPHS_WIDTH-->" => string(sizes.figure.width),
        "<!--SOMEGRAPHS_HEIGHT-->" => string(sizes.figure.height),
    )
end

# The notebook output of an HTML `drawing` rendered in a notebook: its PNG, and its page in an iframe. The id which
# pairs the PNG with the iframe is a hash of the PNG and the page, so the same drawing always writes the same output.
function notebook_page_output(drawing::Drawing)::String
    notebook_png = drawing._notebook_png
    notebook_page = drawing._notebook_page
    @assert notebook_png !== nothing && notebook_page !== nothing
    sizes = notebook_png.sizes
    @assert sizes !== nothing
    png_bytes = notebook_png.content
    @assert png_bytes isa Vector{UInt8}
    context = SHA.SHA2_256_CTX()
    SHA.update!(context, png_bytes)
    SHA.update!(context, codeunits(notebook_page))
    output_id = bytes2hex(SHA.digest!(context))[1:32]
    return replace(
        NOTEBOOK_PAGE_TEMPLATE,
        "<!--SOMEGRAPHS_ID-->" => output_id,
        "<!--SOMEGRAPHS_IMAGE-->" => data_uri("image/png", png_bytes),
        "<!--SOMEGRAPHS_WIDTH-->" => string(sizes.figure.width),
        "<!--SOMEGRAPHS_HEIGHT-->" => string(sizes.figure.height),
        "<!--SOMEGRAPHS_PAGE-->" => html_attribute_text(notebook_page),
    )
end

# The base64 data URI of a `content` of the `mime_type`.
function data_uri(mime_type::AbstractString, content::Union{Vector{UInt8}, String})::String
    return "data:$(mime_type);base64,$(Base64.base64encode(content))"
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
# graph uses, from the `fonts_bytes` by their URLs. The page of a notebook output holds the `notebook_part` at the start
# of its body, and a file holds nothing there.
Base.@nospecializeinfer function page_html(
    template::AbstractString,
    @nospecialize(graph::SomeGraphsSchema.Graph),
    graph_message::AbstractString;
    placement_message::Maybe{AbstractString} = nothing,
    notebook_part::Maybe{AbstractString} = nothing,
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
        "<!--SOMEGRAPHS_NOTEBOOK_PART-->" => something(notebook_part, ""),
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

# A text which can be in a quoted HTML attribute: `&`, `<`, `>`, `"` and `'` are written as their entities.
function html_attribute_text(text::AbstractString)::String
    return replace(text, "&" => "&amp;", "<" => "&lt;", ">" => "&gt;", "\"" => "&quot;", "'" => "&#x27;")
end

end  # module
