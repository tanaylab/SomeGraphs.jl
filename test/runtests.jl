using Documenter
using Test

using Clustering
using Distances
using NamedArrays
using SomeGraphs
using NestedTests
using NodeJS_22_jll
using OrderedCollections
using SparseArrays

import Random
import SomeGraphs.Common.JSON
import SomeGraphs.Common.Maybe
import SomeGraphs.Common.hover_lines_texts
import SomeGraphs.Utilities.entities_hovers
import SomeGraphs.Utilities.joined_hovers

test_prefixes(ARGS)
abort_on_first_failure(true)

CSS_ID_REGEX = r"""id="([^"]+)"""
TRACE_REGEX = r"""trace([-_a-zA-Z0-9]+)"""
CLASS_REGEX = r"""class="([-_a-zA-Z]*[0-9][-_a-zA-Z0-9]*)"""
HTML_ID_REGEX = r"""id=([-_a-zA-Z0-9]+)"""

function normalize_ids(
    text::AbstractString,
    replace_prefix::AbstractString,
    capture_regex::Regex,
    match_prefix::AbstractString,
)::AbstractString
    seen = Dict{AbstractString, Int}()
    for id in eachmatch(capture_regex, text)
        index = get(seen, id.captures[1], nothing)
        if index === nothing
            index = length(seen) + 1
            seen[id.captures[1]] = index
        end
    end
    replacements = sort(
        ["$(match_prefix)$(id)" => "$(replace_prefix)$(index)" for (id, index) in seen];
        by = (pair) -> length(pair.first),
        rev = true,
    )
    return replace(text, replacements...)
end

# Drop indentation and collapse runs of spaces so that differences in how Plotly templates indent the markup do not
# matter when comparing against the expected files.
function normalize_spaces(text::AbstractString)::AbstractString
    text = replace(text, r"^ +"m => "")
    text = replace(text, r" +" => " ")
    return text
end

function normalize_svg(svg::AbstractString)::AbstractString
    svg = normalize_ids(svg, "id-", CSS_ID_REGEX, "")
    svg = normalize_ids(svg, "class-", CLASS_REGEX, "")
    svg = normalize_ids(svg, "trace-", TRACE_REGEX, "trace")
    svg = replace(svg, " style=\"\"" => "", ">" => ">\n")
    return normalize_spaces(svg)
end

BINARY_ARRAY_REGEX = r"""\{[^{}]*"bdata":[^{}]*\}"""

PLOTLY_ELEMENT_TYPES = Dict(
    "f4" => Float32,
    "f8" => Float64,
    "i1" => Int8,
    "u1" => UInt8,
    "i2" => Int16,
    "u2" => UInt16,
    "i4" => Int32,
    "u4" => UInt32,
)

# A binary Plotly array, as the JSON numbers it holds (column by column, as JSON nests a Julia matrix), so the expected
# files show the numbers. A gap (`NaN`) is `null`.
function decoded_binary_array(binary::AbstractString)::String
    fields = JSON.parse(binary)
    n_columns, n_rows = split(fields["shape"], ",")
    elements =
        reinterpret(PLOTLY_ELEMENT_TYPES[fields["dtype"]], SomeGraphs.Heatmaps.Base64.base64decode(fields["bdata"]))
    n_rows = parse(Int, n_rows)
    columns = [
        [
            element isa AbstractFloat && isnan(element) ? nothing : element for
            element in elements[((column_index - 1) * n_rows + 1):(column_index * n_rows)]
        ] for column_index in 1:parse(Int, n_columns)
    ]
    return JSON.json(columns)
end

function normalize_html(html::AbstractString)::AbstractString
    html = replace(html, BINARY_ARRAY_REGEX => decoded_binary_array)
    html = normalize_ids(html, "id-", HTML_ID_REGEX, "")
    html = replace(html, ",\"" => ",\n\"", ",{" => ",\n{", ",[" => ",\n[")
    return normalize_spaces(html)
end

struct ResultFile
    path::AbstractString
    content::AbstractString
end

function Base.show(io::IO, result_file::ResultFile)::Nothing  # UNTESTED
    print(io, result_file.path)
    return nothing
end

function Base.:(==)(left_file::ResultFile, right_file::ResultFile)::Bool
    return left_file.content == right_file.content
end

function test_svg(graph::Graph, path::AbstractString)::Nothing
    actual_path = "actual/" * path
    save_graph(graph, actual_path)
    actual_svg = open(actual_path, "r") do file
        return read(file, String)
    end
    actual_svg = normalize_svg(actual_svg)

    open(actual_path, "w") do file
        write(file, actual_svg)
        return nothing
    end
    actual_result = ResultFile("test/" * actual_path, chomp(actual_svg))

    expected_path = "expected/" * path
    expected_svg = open(expected_path, "r") do file
        return read(file, String)
    end
    expected_svg = normalize_spaces(expected_svg)
    expected_result = ResultFile("test/" * expected_path, chomp(expected_svg))

    @test actual_result == expected_result
    return nothing
end

function test_html(graph::Graph, path::AbstractString)::Nothing
    actual_path = "actual/" * path
    save_graph(graph, actual_path)
    actual_html = open(actual_path, "r") do file
        return read(file, String)
    end
    actual_html = normalize_html(actual_html)

    open(actual_path, "w") do file
        write(file, actual_html)
        return nothing
    end

    actual_result = ResultFile("test/" * actual_path, actual_html)

    expected_path = "expected/" * path
    expected_html = open(expected_path, "r") do file
        return read(file, String)
    end
    expected_html = normalize_spaces(expected_html)
    expected_result = ResultFile("test/" * expected_path, expected_html)

    @test actual_result == expected_result
    return nothing
end

function test_legend(set_title::Function, graph::Graph, path_prefix::AbstractString)::Nothing
    nested_test("()") do
        test_html(graph, path_prefix * ".legend.html")
        return nothing
    end

    nested_test("title") do
        set_title()
        test_html(graph, path_prefix * ".legend.title.html")
        return nothing
    end

    return nothing
end

nested_test("doctests") do
    return doctest(SomeGraphs; manual = "src")
end

mkpath("actual")

include("validations.jl")
include("number_texts.jl")
include("common.jl")
include("utilities.jl")
include("sources.jl")
include("distributions.jl")
include("scatters.jl")
include("bars.jl")
include("heatmaps.jl")
include("workloads.jl")
