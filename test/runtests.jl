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
import SomeGraphs.ExportDriver.export_call
import SomeGraphs.ExportDriver.start_export_driver
import SomeGraphs.ExportDriver.stop_export_driver
import SomeGraphs.Pages.Base64
import SomeGraphs.SchemaConverter
import SomeGraphs.SchemaConverter.schema_graph
import SomeGraphs.SchemaConverter.some_graphs_graph
import SomeGraphs.SchemaConverter.some_graphs_value
import SomeGraphs.SomeGraphsSchema
import SomeGraphs.Utilities.SidesContent
import SomeGraphs.Utilities.axis_screen_ticks_angle
import SomeGraphs.Utilities.entities_hovers
import SomeGraphs.Utilities.joined_hovers
import SomeGraphs.Utilities.plotly_axis_value
import SomeGraphs.Utilities.plotly_figure
import SomeGraphs.Utilities.plotly_layout
import SomeGraphs.Utilities.scale_axis_values
import SomeGraphs.Utilities.scale_size_values
import SomeGraphs.Utilities.sizes_legend_entries
import SomeGraphs.Utilities.text_size
import SomeGraphs.Utilities.validate_colors
import SomeGraphs.Utilities.validate_values

test_prefixes(ARGS)
abort_on_first_failure(true)

const CSS_ID_REGEX = r"""id="([^"]+)"""
const TRACE_REGEX = r"""trace([-_a-zA-Z0-9]+)"""
const CLASS_REGEX = r"""class="([-_a-zA-Z]*[0-9][-_a-zA-Z0-9]*)"""

# The revision of the view in a figure's JSON (see `ui_revision`).
const UI_REVISION_REGEX = r""""uirevision":"[0-9a-f]{16}",?"""

# A Node stub of Plotly's `relayout` for a test's program. It records each update of a figure in the `updates`, without
# its `_doNotReportToPy` marker. An update without the marker is an error, since Plotly's notebook widget would send it
# back to Python.
const RECORD_RELAYOUT_SCRIPT = """
    function record_relayout(updates, update) {
      if (update._doNotReportToPy !== true) {
        throw new Error("a relayout is not marked _doNotReportToPy");
      }
      const { _doNotReportToPy, ...unmarked_update } = update;
      updates.push(unmarked_update);
    }
    """

# The names of the entries of the legends of the full figure of a `graph`: of its traces shown in a legend.
function legend_entries_names(graph::Graph)::Vector{String}
    return String[
        String(trace.fields[:name]) for
        trace in graph_to_figure(graph).data if get(trace.fields, :showlegend, false) === true
    ]
end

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

const PLOTLY_ELEMENT_TYPES = Dict(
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
    save_graph(graph; output_file = actual_path)
    actual_svg = open(actual_path, "r") do file
        return read(file, String)
    end
    actual_svg = normalize_svg(actual_svg)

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

# Check the figure of the graph, and save its page as `actual/<path>`, which holds the graph's wire message.
function test_html(graph::Graph, path::AbstractString)::Nothing
    # Each graph converts to the schema's structs, which write its wire message.
    message, buffers = SomeGraphsSchema.to_wire(schema_graph(graph); name = "graph")
    @test !isempty(message)

    # Converted back to SomeGraphs.jl's structs, the graph writes the same wire message. The schema holds integer values
    # as floating point ones, so the figure may differ from that of the graph (e.g. a hover shows `1.00` for `1`). A
    # second round trip changes nothing more, so it draws the same figure.
    round_tripped_graph = some_graphs_graph(schema_graph(graph))
    @test SomeGraphsSchema.to_wire(schema_graph(round_tripped_graph); name = "graph") == (message, buffers)
    @test graph_to_json(some_graphs_graph(schema_graph(round_tripped_graph))) == graph_to_json(round_tripped_graph)

    # The schema's graph draws the figure of the round-tripped graph, and has the graph's page message.
    converted_graph = schema_graph(graph)
    @test is_unspecialized_type(typeof(converted_graph))
    @test endswith("$(converted_graph)", " (use .fig to show the graph)")
    @test converted_graph.json == graph_to_json(round_tripped_graph)
    @test converted_graph.scripted_json == graph_to_json(round_tripped_graph; kind = ScriptedFigure)
    @test SomeGraphs.Images.page_message(converted_graph) == SomeGraphs.Images.page_message(graph)
    sizes = converted_graph.sizes
    @test sizes isa SomeGraphsSchema.GraphSizes
    @test (sizes.figure.width, sizes.figure.height) ==
          (round_tripped_graph.sizes.figure.width, round_tripped_graph.sizes.figure.height)
    compiled_sizes = compile_graph(converted_graph).sizes
    @test (compiled_sizes.figure.width, compiled_sizes.figure.height) == (sizes.figure.width, sizes.figure.height)

    # SomeGraphs writes a figure's JSON itself, as `JSON.json` would, with the double click and the Plotly toolbar it
    # configures (see `config_fields`).
    for kind in (PlainFigure, ScriptedFigure)
        expected_figure = JSON.parse(JSON.json(graph_to_figure(graph; kind)))
        expected_figure["config"]["doubleClick"] = "reset"
        expected_figure["config"]["showSendToCloud"] = false
        expected_figure["config"]["showAxisRangeEntryBoxes"] = false
        expected_figure["config"]["editSelection"] = false
        @test JSON.parse(graph_to_json(graph; kind)) == expected_figure
        # Each trace has a `uid` of its own, which keeps what the user did to it when a browser draws a new figure.
        traces = expected_figure["data"]
        @test all(trace -> haskey(trace, "uid"), traces)
        @test allunique(get(trace, "uid", nothing) for trace in traces)
    end

    actual_path = new_actual_path(path)
    save_graph(graph; output_file = actual_path)
    @test occursin(SomeGraphs.Images.page_message(graph), read(actual_path, String))
    return nothing
end

# The value at a `path` of a parsed JSON `value`, as Plotly's `update` takes it (e.g. `xaxis2.range` or `shapes[3].x0`).
function json_path_value(value::Any, path::AbstractString)::Any
    for part in split(path, r"[.\[\]]"; keepempty = false)
        value = value isa AbstractVector ? value[parse(Int, part) + 1] : value[part]
    end
    return value
end

# Whether two values of a figure's field (numbers, `nothing`, or vectors of them) are the same, up to rounding.
function is_same_field_value(left::Any, right::Any)::Bool
    if left isa AbstractVector && right isa AbstractVector
        return length(left) == length(right) && all(is_same_field_value.(left, right))
    elseif left === nothing || right === nothing || left isa AbstractString || right isa AbstractString
        return left == right
    else
        return isapprox(left, right; rtol = 1e-4, atol = 1e-4)
    end
end

# The paths of the fields which differ, when `SOME_GRAPHS_SCRIPT` patches the scripted figure of the `graph` laid out
# at the `from_size` for the plot's size at the `to_size`, from the figure laid out at the `to_size`. These are checked
# for the patched fields, every axis' domain and ticks, and every shape. Also gives the number of patches.
function pixels_mismatches(graph::Graph; from_size::PixelSize, to_size::PixelSize)::Tuple{Vector{String}, Int}
    graph.configuration.figure.size = MaybePixelSize(; width = from_size.width, height = from_size.height)
    from_json = graph_to_json(graph; kind = ScriptedFigure)
    graph.configuration.figure.size = MaybePixelSize(; width = to_size.width, height = to_size.height)
    to_figure = JSON.parse(graph_to_json(graph; kind = ScriptedFigure))
    plot_size = graph.sizes.plot
    program = """
        $(SOME_GRAPHS_SCRIPT)
        const figure = $(from_json);
        const size = { w: $(plot_size.width), h: $(plot_size.height) };
        const graph = { data: figure.data, layout: figure.layout, on: () => {}, _fullLayout: { _size: size } };
        const set = (object, path, value) => {
          const parts = path.split(/[.[\\]]/).filter((part) => part !== "");
          const last = parts.pop();
          parts.reduce((each, part) => each[part], object)[last] = value;
        };
        const plotly = {
          update: (graph, data_update, layout_update, traces) => {
            for (const [path, values] of Object.entries(data_update)) {
              if (path !== "_doNotReportToPy") {
                traces.forEach((trace, index) => { graph.data[trace][path] = values[index]; });
              }
            }
            for (const [path, value] of Object.entries(layout_update)) {
              if (path !== "_doNotReportToPy") {
                set(graph.layout, path, value);
              }
            }
          },
          restyle: () => {},
          relayout: () => {},
        };
        some_graphs_attach(graph, plotly);
        console.log(JSON.stringify({ data: graph.data, layout: graph.layout }));
        """
    patched_figure = JSON.parse(read(`$(NodeJS_22_jll.node()) -e $(program)`, String))
    mismatches = String[]
    patches = get(get(get(patched_figure["layout"], "meta", Dict()), "some_graphs_pixels", Dict()), "patches", [])
    for patch in patches
        trace = get(patch, "trace", nothing)
        patched = trace === nothing ? patched_figure["layout"] : patched_figure["data"][trace + 1]
        expected = trace === nothing ? to_figure["layout"] : to_figure["data"][trace + 1]
        if !is_same_field_value(json_path_value(patched, patch["path"]), json_path_value(expected, patch["path"]))
            push!(mismatches, trace === nothing ? patch["path"] : "data[$(trace)].$(patch["path"])")  # UNTESTED
        end
    end
    # Every domain, every axis' ticks and every shape follow too, patched or not.
    for (key, value) in to_figure["layout"]
        for field in ("domain", "tickvals")
            if value isa AbstractDict &&
               haskey(value, field) &&
               !is_same_field_value(get(patched_figure["layout"][key], field, nothing), value[field])
                push!(mismatches, "$(key).$(field)")  # UNTESTED
            end
        end
    end
    for (index, shape) in enumerate(get(to_figure["layout"], "shapes", []))
        for key in ("x0", "x1", "y0", "y1")
            if !is_same_field_value(
                get(patched_figure["layout"]["shapes"][index], key, nothing),
                get(shape, key, nothing),
            )
                push!(mismatches, "shapes[$(index - 1)].$(key)")  # UNTESTED
            end
        end
    end
    return (mismatches, length(patches))
end

nested_test("doctests") do
    return doctest(SomeGraphs; manual = "src")
end

mkpath("actual")

include("validations.jl")
include("number_texts.jl")
include("templates.jl")
include("common.jl")
include("utilities.jl")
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
include("interactions.jl")

run_nested_tests()
