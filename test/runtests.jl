using SomeGraphs

using Documenter
using Test

using Clustering
using Distances
using NamedArrays
using SomeGraphs.Validations
using NestedTests
using NodeJS_22_jll
using OrderedCollections
using SparseArrays

import Random
import SomeGraphs.Common.CellRun
import SomeGraphs.Common.GenericSize
import SomeGraphs.Common.JSON
import SomeGraphs.Common.Maybe
import SomeGraphs.Common.TanayLabUtilities.Types.is_unspecialized_type
import SomeGraphs.Common.current_cell_run
import SomeGraphs.Common.hover_lines_texts
import SomeGraphs.Common.ijulia_cell_id
import SomeGraphs.Common.is_notebook_run_request
import SomeGraphs.Common.is_saved_again_allowed
import SomeGraphs.Common.notebook_figure_format
import SomeGraphs.Common.rendered_drawing
import SomeGraphs.ExportDriver
import SomeGraphs.ExportDriver.examples_problems
import SomeGraphs.ExportDriver.export_call
import SomeGraphs.ExportDriver.start_export_driver
import SomeGraphs.NumberTexts.NUMBER_TEXTS_JAVASCRIPT
import SomeGraphs.ExportDriver.stop_export_driver
import SomeGraphs.Pages.Base64
import SomeGraphs.SchemaConverter
import SomeGraphs.SchemaConverter.schema_graph
import SomeGraphs.SchemaConverter.some_graphs_graph
import SomeGraphs.SchemaConverter.some_graphs_value
import SomeGraphs.SomeGraphsSchema
import SomeGraphs.SomeGraphsSchema.number_text_body
import SomeGraphs.SomeGraphsSchema.percent_text_body
import SomeGraphs.SomeGraphsSchema.scientific_text_body

test_prefixes(ARGS)
abort_on_first_failure(true)

const CSS_ID_REGEX = r"""id="([^"]+)"""
const TRACE_REGEX = r"""trace([-_a-zA-Z0-9]+)"""
const CLASS_REGEX = r"""class="([-_a-zA-Z]*[0-9][-_a-zA-Z0-9]*)"""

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

# The text of the script element of a page with the `id`, without the spaces around it.
function page_element_text(html::AbstractString, id::AbstractString)::String
    element_match = match(Regex("<script type=\"application/json\" id=\"$(id)\">(.*?)</script>", "s"), html)
    @assert element_match !== nothing
    return String(strip(element_match[1]))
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

# The content of an expected file, or nothing if there is none yet. A new test then fails like any other, and the run
# goes on to the rest of the tests.
function read_expected(expected_path::AbstractString)::String
    if isfile(expected_path)
        return read(expected_path, String)
    else
        return ""  # UNTESTED
    end
end

# The actual files written so far in this run.
const ACTUAL_PATHS = Set{String}()

# The path of a new actual file. Test cases may run in parallel, so writing the same actual file twice is an error.
function new_actual_path(path::AbstractString)::String
    if path in ACTUAL_PATHS
        error("test/actual/$(path) is written by more than one test case")  # UNTESTED
    end
    push!(ACTUAL_PATHS, path)
    return "actual/" * path
end

# Save the graph as `actual/<path>` and compare it with `expected/<expected>`. Cases which must draw the same graph each
# write their own actual file, and share their `expected` file.
function test_svg(graph::Graph, path::AbstractString; expected::AbstractString = path)::Nothing
    actual_path = new_actual_path(path)
    actual_svg = normalize_svg(render_graph(graph; format = SvgFormat).content)

    open(actual_path, "w") do file
        write(file, actual_svg)
        return nothing
    end
    actual_result = ResultFile("test/" * actual_path, chomp(actual_svg))

    expected_path = "expected/" * expected
    expected_svg = normalize_spaces(read_expected(expected_path))
    expected_result = ResultFile("test/" * expected_path, chomp(expected_svg))

    @test actual_result == expected_result
    return nothing
end

# Check the wire message of the graph, and save its page as `actual/<path>`, which holds the message.
function test_html(graph::Graph, path::AbstractString)::Nothing
    # Each graph converts to the schema's structs, which write its wire message.
    message, buffers = SomeGraphsSchema.to_wire(schema_graph(graph); name = "graph")
    @test !isempty(message)

    # Converted back to SomeGraphs.jl's structs, the graph writes the same wire message.
    round_tripped_graph = some_graphs_graph(schema_graph(graph))
    @test SomeGraphsSchema.to_wire(schema_graph(round_tripped_graph); name = "graph") == (message, buffers)

    # The schema's graph has the graph's page message.
    converted_graph = schema_graph(graph)
    @test is_unspecialized_type(typeof(converted_graph))
    @test endswith("$(converted_graph)", " (use show_graph to show the graph)")
    @test SomeGraphs.Images.page_message(converted_graph) == SomeGraphs.Images.page_message(graph)

    actual_path = new_actual_path(path)
    page = render_graph(graph; format = HtmlFormat).content
    write(actual_path, page)
    @test occursin(SomeGraphs.Images.page_message(graph), page)
    return nothing
end

# The placement of a heatmap `graph`, as the export page computes it.
function computed_placement(graph::HeatmapGraph)::HeatmapGraphPlacement
    return HeatmapGraphPlacement(;
        rows = side_placement(rows_side(graph)),
        columns = side_placement(columns_side(graph)),
    )
end

nested_test("doctests") do
    return doctest(SomeGraphs; manual = "src")
end

mkpath("actual")

include("validations.jl")
include("number_texts.jl")
include("templates.jl")
include("common.jl")
include("export_driver.jl")
include("schema_converter.jl")
include("helpers.jl")
include("flips.jl")
include("puts_and_copies.jl")
include("sources.jl")
include("distributions.jl")
include("scatters.jl")
include("bars.jl")
include("heatmaps.jl")
include("pages.jl")
include("notebook_outputs.jl")
include("workloads.jl")

run_nested_tests()
