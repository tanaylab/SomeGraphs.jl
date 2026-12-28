function test_same_palette(actual_palette::ContinuousColors, expected_palette::ContinuousColors)::Nothing
    @test length(actual_palette) == length(expected_palette)
    for ((actual_value, actual_color), (expected_value, expected_color)) in zip(actual_palette, expected_palette)
        @test abs(actual_value - expected_value) < 1e-7
        @test actual_color == expected_color
    end
end

# The keywords of a `save_graph` call of a case of the fixture of the wrapper shape, which saves in the `directory`.
function wrapper_shape_save_keywords(
    inputs::AbstractDict,
    directory::AbstractString,
    call_size::MaybePixelSize,
)::Dict{Symbol, Any}
    keywords = Dict{Symbol, Any}(:directory => directory, :size => call_size)
    if haskey(inputs, "format")
        keywords[:format] = getfield(SomeGraphs, Symbol(inputs["format"]))
    end
    if haskey(inputs, "base_path")
        keywords[:base_path] = inputs["base_path"]
    end
    return keywords
end

# The keywords of a `show_graph` call of a case of the fixture of the wrapper shape. A case's directory `"."` is the
# `directory`, and a left out directory is the default one.
function wrapper_shape_show_keywords(
    inputs::AbstractDict,
    directory::AbstractString,
    call_size::MaybePixelSize,
)::Dict{Symbol, Any}
    keywords = wrapper_shape_save_keywords(inputs, directory, call_size)
    if !haskey(inputs, "directory")
        delete!(keywords, :directory)
    elseif inputs["directory"] === nothing
        keywords[:directory] = nothing
    end
    return keywords
end

nested_test("common") do
    # The nearest Float32 of -3.741844438739224 is above it, and the nearest of 4.1 is below it, so a range rounded to
    # the nearest would leave out the values it was made from.
    nested_test("range") do
        range = Range(; minimum = -3.741844438739224, maximum = 4.1)
        @test range.minimum <= -3.741844438739224
        @test range.maximum >= 4.1
        exact_range = Range(; minimum = 0, maximum = 0.5)
        @test exact_range.minimum === 0.0f0
        @test exact_range.maximum === 0.5f0
    end

    # A function is compiled once for all the kinds of graphs, of configurations and of configuration halves.
    nested_test("unspecialized_types") do
        @test is_unspecialized_type(Graph)
        @test is_unspecialized_type(HeatmapGraph)
        @test is_unspecialized_type(HeatmapGraphConfiguration)
        @test is_unspecialized_type(AxisConfigurationFields)
        @test !is_unspecialized_type(Range)
    end

    # The copy has the same data values, and any field of it can be set without changing the original.
    nested_test("clone_graph_sharing_data") do
        mask = [true, false, true]
        graph = heatmap_graph(; entries = MatrixTitledData(; matrix = [0 1 2; 7 6 5]))
        graph.data.columns.entities.mask = mask

        nested_test("()") do
            tree = hclust(pairwise(Euclidean(), graph.data.entries.matrix; dims = 2))
            graph.data.columns.arrangement.hclust = tree
            graph.data.rows.annotations = [AnnotationData(; values = VectorTitledData(; vector = [1, 2]))]
            copied_graph = clone_graph_sharing_data(graph)
            @test copied_graph.data !== graph.data
            @test copied_graph.data.columns !== graph.data.columns
            @test copied_graph.data.rows.annotations !== graph.data.rows.annotations
            @test copied_graph.configuration !== graph.configuration
            @test copied_graph.data.entries.matrix === graph.data.entries.matrix
            @test copied_graph.data.columns.entities.mask === mask
            @test copied_graph.data.columns.arrangement.hclust === tree
            @test copied_graph.data.rows.annotations[1].values.vector === graph.data.rows.annotations[1].values.vector

            copied_graph.data.figure_title = "Copy"
            copied_graph.data.columns.entities.mask = nothing
            copied_graph.configuration.columns.dendogram_size = 40
            @test graph.data.figure_title === nothing
            @test graph.data.columns.entities.mask === mask
            @test graph.configuration.columns.dendogram_size == 0
            return nothing
        end

        nested_test("placement") do
            graph.configuration.columns.order_source = GruvaeusWainerTreeReorder
            copied_graph = clone_graph_sharing_data(graph)
            placement = graph_placement(graph)
            copied_graph.configuration.columns.ticks_angle = 45
            reuse_placement!(copied_graph, graph)
            @test graph_placement(copied_graph) === placement
            return nothing
        end
    end

    nested_test("margins") do
        margins = MarginsConfiguration()
        context = ValidationContext(["margins"])
        validate(context, margins)

        nested_test("left") do
            margins.left = -1
            @test_throws chomp("""
                               ArgumentError: too low margins.left: -1
                               is not at least: 0
                               """) validate(context, margins)
        end

        nested_test("right") do
            margins.right = -1
            @test_throws chomp("""
                               ArgumentError: too low margins.right: -1
                               is not at least: 0
                               """) validate(context, margins)
        end

        nested_test("top") do
            margins.top = -1
            @test_throws chomp("""
                               ArgumentError: too low margins.top: -1
                               is not at least: 0
                               """) validate(context, margins)
        end

        nested_test("bottom") do
            margins.bottom = -1
            @test_throws chomp("""
                               ArgumentError: too low margins.bottom: -1
                               is not at least: 0
                               """) validate(context, margins)
        end
    end

    nested_test("json") do
        graph = distribution_graph(;
            distribution = DistributionData(; values = VectorTitledData(; vector = [0, 0, 1, 1, 1, 3])),
            figure_title = "json title",
        )
        json = figure_to_json(compile_graph(graph))
        @test json isa AbstractString
        @test occursin("\"data\"", json)
        @test occursin("\"layout\"", json)
        @test occursin("json title", json)
        return nothing
    end

    # SomeGraphs writes each value of a figure's JSON itself, exactly as `JSON.json` would.
    nested_test("json_values") do
        for value in ("a\"b\\c\b\f\n\r\t\x01\x7f/", SubString("abc", 2), :symbol)
            io = IOBuffer()
            SomeGraphs.Common.write_json_value(io, value)
            @test String(take!(io)) == JSON.json(value)
        end
        @test_throws ArgumentError SomeGraphs.Common.write_json_value(IOBuffer(), NaN32)
        @test_throws ArgumentError SomeGraphs.Common.write_json_value(IOBuffer(), 1 // 2)
        return nothing
    end

    nested_test("graph_figure") do
        graph = distribution_graph(;
            distribution = DistributionData(; values = VectorTitledData(; vector = [0, 0, 1, 1, 1, 3])),
        )
        figure =
            GraphFigure(; figure = graph_to_figure(graph), sizes = final_sizes(graph), graph_kind = "DistributionGraph")
        @test figure_to_json(figure) == graph_to_json(graph)
        return nothing
    end

    # A drawing's content is bytes for a PNG or a PDF and text otherwise, and only an HTML page has no sizes.
    nested_test("drawing") do
        graph = distribution_graph(;
            distribution = DistributionData(; values = VectorTitledData(; vector = [0, 0, 1, 1, 1, 3])),
        )
        sizes = final_sizes(graph)
        graph_kind = "DistributionGraph"

        drawing = Drawing(; format = PngFormat, content = UInt8[1, 2], sizes, graph_kind)
        @test drawing.content == UInt8[1, 2]
        @test drawing.sizes === sizes
        @test Drawing(; format = SvgFormat, content = "<svg/>", sizes, graph_kind).content == "<svg/>"
        @test Drawing(; format = HtmlFormat, content = "<html/>", sizes = nothing, graph_kind).sizes === nothing

        @test_throws "the content of a drawing of PngFormat must be bytes" Drawing(;
            format = PngFormat,
            content = "png",
            sizes,
            graph_kind,
        )
        @test_throws "the content of a drawing of SvgFormat must be text" Drawing(;
            format = SvgFormat,
            content = UInt8[1],
            sizes,
            graph_kind,
        )
        @test_throws "a drawing of StandaloneHtmlFormat must have no sizes" Drawing(;
            format = StandaloneHtmlFormat,
            content = "<html/>",
            sizes,
            graph_kind,
        )
        @test_throws "a drawing of PdfFormat must have sizes" Drawing(;
            format = PdfFormat,
            content = UInt8[1],
            sizes = nothing,
            graph_kind,
        )
        return nothing
    end

    nested_test("wire") do
        graph = distribution_graph(;
            distribution = DistributionData(; values = VectorTitledData(; vector = [0, 0, 1, 1, 1, 3])),
        )
        text, buffers = graph_to_wire(graph)
        @test JSON.parse(text)["value"]["kind"] == "DistributionGraph"
        @test length(buffers) == 1
        return nothing
    end

    # The cases of the fixture of the wrapper shape. Each case's graph is the value of its wire form. A save case saves
    # in a new directory, and so does a show case which gives the directory `"."`, or the default directory `"."`.
    nested_test("wrapper_shape") do
        fixtures_directory = joinpath(@__DIR__, "fixtures", "wrapper_shape")
        for file_name in readdir(fixtures_directory)
            nested_test(chop(file_name; tail = length(".json"))) do
                fixture = JSON.parse(read(joinpath(fixtures_directory, file_name), String))
                inputs = fixture["inputs"]
                message = JSON.json(
                    Dict("version" => SomeGraphsSchema.SCHEMA_VERSION, "buffers" => [], "value" => inputs["graph"]),
                )
                graph = some_graphs_graph(SomeGraphsSchema.from_wire(SomeGraphsSchema.Graph, message))
                size_input = get(inputs, "size", nothing)
                call_size = if size_input === nothing
                    MaybePixelSize()
                else
                    MaybePixelSize(; width = size_input["width"], height = size_input["height"])
                end
                function_name = inputs["function"]
                directory = mktempdir()
                call = if function_name == "compile"
                    () -> compile_graph(graph; size = call_size)
                elseif function_name == "render"
                    () -> render_graph(graph; format = getfield(SomeGraphs, Symbol(inputs["format"])), size = call_size)
                elseif function_name == "show"
                    n_shows = get(inputs, "is_saved_twice", false) ? 2 : 1
                    () -> last([
                        show_graph(graph; wrapper_shape_show_keywords(inputs, directory, call_size)...) for
                        _ in 1:n_shows
                    ])
                else
                    @assert function_name == "save"
                    n_saves = get(inputs, "is_saved_twice", false) ? 2 : 1
                    () -> for _ in 1:n_saves
                        save_graph(graph; wrapper_shape_save_keywords(inputs, directory, call_size)...)
                    end
                end

                default_format = default_figure_format()
                default_directory = default_figure_directory()
                if haskey(inputs, "default_format")
                    set_figure_defaults(; format = getfield(SomeGraphs, Symbol(inputs["default_format"])))
                end
                if haskey(inputs, "default_directory")
                    set_figure_defaults(; directory = inputs["default_directory"] === nothing ? nothing : directory)
                end
                try
                    if haskey(fixture, "error")
                        @test fixture["error"] == "invalid"
                        @test_throws ArgumentError call()
                    elseif function_name == "save"
                        call()
                        @test readdir(directory) == [fixture["expected"]["file_name"]]
                    else
                        expected = fixture["expected"]
                        result = call()
                        @test result.graph_kind == expected["graph_kind"]
                        expected_size = expected["figure_size"]
                        if expected_size === nothing
                            @test result.sizes === nothing
                        else
                            @test result.sizes.figure.width == expected_size["width"]
                            @test result.sizes.figure.height == expected_size["height"]
                        end
                        if function_name != "compile"
                            @test string(result.format) == expected["format"]
                            @test (result.content isa Vector{UInt8}) == (expected["content_type"] == "bytes")
                        end
                        if function_name == "show"
                            expected_file_name = expected["file_name"]
                            @test readdir(directory) ==
                                  (expected_file_name === nothing ? String[] : [expected_file_name])
                        end
                    end
                finally
                    set_figure_defaults(; format = default_format, directory = default_directory)
                end
                return nothing
            end
        end
        return nothing
    end

    # A given length grows if the content needs more, as Plotly's default does.
    nested_test("compile_grows") do
        graph = distribution_graph(;
            distribution = DistributionData(; values = VectorTitledData(; vector = [0, 0, 1, 1, 1, 3])),
        )
        figure = compile_graph(graph; size = MaybePixelSize(; height = 10))
        @test figure.sizes.figure.height > 10
        @test compile_graph(graph).sizes.figure.height == 450
        return nothing
    end

    # Showing saves a file only in a directory. A drawing is shown and saved as it is.
    nested_test("show_and_save") do
        graph = distribution_graph(;
            distribution = DistributionData(; values = VectorTitledData(; vector = [0, 0, 1, 1, 1, 3])),
        )
        directory = mktempdir()
        @test show_graph(graph; format = SvgFormat, directory = nothing).format == SvgFormat
        default_directory = default_figure_directory()
        @test default_directory == "."
        set_figure_defaults(; directory)
        try
            @test show_graph(graph; format = SvgFormat).format == SvgFormat
            drawing = render_graph(graph; format = HtmlFormat)
            @test show_drawing(drawing; base_path = "shown") === drawing
            @test show_drawing(drawing; directory = nothing, base_path = "hidden") === drawing
            save_drawing(drawing; base_path = "saved")
            save_drawing(drawing; directory = nothing, base_path = joinpath(directory, "working"))
            save_graph(graph; format = HtmlFormat, base_path = "named")
            show_graph(graph; format = HtmlFormat, base_path = "default")
        finally
            set_figure_defaults(; directory = default_directory)
        end
        @test readdir(directory) ==
              ["default.html", "distribution.svg", "named.html", "saved.html", "shown.html", "working.html"]
        base_path_script = r"id=\"somegraphs-base-path\">\s*(\S+)\s*</script>"
        @test match(base_path_script, read(joinpath(directory, "named.html"), String)).captures[1] == "\"named\""
        @test match(base_path_script, read(joinpath(directory, "default.html"), String)).captures[1] == "\"default\""
        @test match(base_path_script, read(joinpath(directory, "saved.html"), String)).captures[1] == "null"
        return nothing
    end

    nested_test("notebook_display") do
        graph = distribution_graph(;
            distribution = DistributionData(; values = VectorTitledData(; vector = [0, 0, 1, 1, 1, 3])),
        )
        png_drawing = render_graph(graph; format = PngFormat)
        @test showable(MIME"image/png"(), png_drawing)
        @test !showable(MIME"image/svg+xml"(), png_drawing)
        @test repr(MIME"image/png"(), png_drawing) == png_drawing.content
        svg_drawing = render_graph(graph; format = SvgFormat)
        @test showable(MIME"image/svg+xml"(), svg_drawing)
        @test !showable(MIME"image/png"(), svg_drawing)
        @test repr(MIME"image/svg+xml"(), svg_drawing) == svg_drawing.content
        html_drawing = render_graph(graph; format = HtmlFormat)
        @test repr(MIME"text/plain"(), html_drawing) ==
              "Drawing(HtmlFormat, DistributionGraph, $(sizeof(html_drawing.content)) bytes)"
        @test repr(png_drawing) == "Drawing(PngFormat, DistributionGraph, $(length(png_drawing.content)) bytes)"
        return nothing
    end

    # An HTML drawing rendered outside a notebook has no notebook output. One rendered in a notebook shows as one output
    # of its PNG and its page for the notebook. Its id is a hash of these, so the same drawing writes the same output.
    nested_test("notebook_html") do
        graph = distribution_graph(;
            distribution = DistributionData(; values = VectorTitledData(; vector = [0, 0, 1, 1, 1, 3])),
        )
        @test !showable(MIME"text/html"(), render_graph(graph; format = HtmlFormat))
        @test !showable(MIME"text/html"(), render_graph(graph; format = PngFormat))

        drawing = rendered_drawing(graph, HtmlFormat, MaybePixelSize(), nothing, true)
        @test drawing.content == render_graph(graph; format = HtmlFormat).content
        notebook_png = drawing._notebook_png
        notebook_page = drawing._notebook_page
        @test notebook_png.format == PngFormat
        @test occursin(SomeGraphs.Pages.NOTEBOOK_PART_TEMPLATE, notebook_page)
        @test replace(notebook_page, SomeGraphs.Pages.NOTEBOOK_PART_TEMPLATE => "") == drawing.content

        @test showable(MIME"text/html"(), drawing)
        output = repr(MIME"text/html"(), drawing)
        id_match = match(r"data-somegraphs-page=\"([0-9a-f]{32})\"", output)
        @test id_match !== nothing
        output_id = id_match[1]
        hashed_bytes = vcat(notebook_png.content, codeunits(notebook_page))
        @test output_id == bytes2hex(SomeGraphs.Pages.SHA.sha256(hashed_bytes))[1:32]
        @test count(output_id, output) == 4
        @test !occursin("<!--SOMEGRAPHS_", output)
        image_uri = "data:image/png;base64,$(SomeGraphs.Pages.Base64.base64encode(notebook_png.content))"
        @test occursin("src=\"$(image_uri)\"", output)
        figure_size = notebook_png.sizes.figure
        @test count("width=\"$(figure_size.width)\"", output) == 2
        @test count("height=\"$(figure_size.height)\"", output) == 2
        @test occursin("srcdoc=\"$(SomeGraphs.Pages.html_attribute_text(notebook_page))\"", output)
        @test SomeGraphs.Pages.html_attribute_text("&<>\"'") == "&amp;&lt;&gt;&quot;&#x27;"
        @test repr(MIME"text/html"(), drawing) == output
        return nothing
    end

    # A PDF drawing rendered outside a notebook has no notebook output. One rendered in a notebook shows as one output
    # of its PNG and the PDF in an iframe.
    nested_test("notebook_pdf") do
        graph = distribution_graph(;
            distribution = DistributionData(; values = VectorTitledData(; vector = [0, 0, 1, 1, 1, 3])),
        )
        @test !showable(MIME"text/html"(), render_graph(graph; format = PdfFormat))

        drawing = rendered_drawing(graph, PdfFormat, MaybePixelSize(), nothing, true)
        notebook_png = drawing._notebook_png
        @test notebook_png.format == PngFormat
        @test drawing._notebook_page === nothing
        figure_size = drawing.sizes.figure
        @test notebook_png.sizes.figure.width == figure_size.width
        @test notebook_png.sizes.figure.height == figure_size.height

        @test showable(MIME"text/html"(), drawing)
        output = repr(MIME"text/html"(), drawing)
        @test !occursin("<!--SOMEGRAPHS_", output)
        base64encode = SomeGraphs.Pages.Base64.base64encode
        @test occursin("src=\"data:image/png;base64,$(base64encode(notebook_png.content))\"", output)
        @test occursin("width=\"$(figure_size.width)\"", output)
        @test occursin("height=\"$(figure_size.height)\"", output)
        @test occursin("atob(\"$(base64encode(drawing.content))\")", output)
        @test occursin("width: calc($(figure_size.width)px + 100px)", output)
        @test occursin("height: calc($(figure_size.height)px + 150px)", output)
        return nothing
    end

    # Some drawings show as one output: the output of each drawing, in order. They don't show if one of them is an HTML
    # or a PDF drawing rendered outside a notebook.
    nested_test("notebook_drawings") do
        graph = distribution_graph(;
            distribution = DistributionData(; values = VectorTitledData(; vector = [0, 0, 1, 1, 1, 3])),
        )
        png_drawing = render_graph(graph; format = PngFormat)
        svg_drawing = render_graph(graph; format = SvgFormat)
        pdf_drawing = rendered_drawing(graph, PdfFormat, MaybePixelSize(), nothing, true)
        html_drawing = rendered_drawing(graph, HtmlFormat, MaybePixelSize(), nothing, true)
        base64encode = SomeGraphs.Pages.Base64.base64encode
        notebook_output = SomeGraphs.Pages.notebook_output

        drawings = Drawings((png_drawing, svg_drawing, pdf_drawing, html_drawing))
        @test drawings.vector == [png_drawing, svg_drawing, pdf_drawing, html_drawing]
        @test showable(MIME"text/html"(), drawings)
        output = repr(MIME"text/html"(), drawings)
        @test output == join(notebook_output.(drawings.vector))
        @test !occursin("<!--SOMEGRAPHS_", output)

        png_output = notebook_output(png_drawing)
        @test occursin("src=\"data:image/png;base64,$(base64encode(png_drawing.content))\"", png_output)
        @test occursin("width=\"$(png_drawing.sizes.figure.width)\"", png_output)
        @test occursin("height=\"$(png_drawing.sizes.figure.height)\"", png_output)
        svg_output = notebook_output(svg_drawing)
        @test occursin("src=\"data:image/svg+xml;base64,$(base64encode(svg_drawing.content))\"", svg_output)
        @test notebook_output(pdf_drawing) == repr(MIME"text/html"(), pdf_drawing)
        @test notebook_output(html_drawing) == repr(MIME"text/html"(), html_drawing)

        vector = [png_drawing]
        @test Drawings(vector).vector == vector
        @test Drawings(vector).vector !== vector
        @test repr(Drawings(vector)) == "Drawings(Drawing[$(repr(png_drawing))])"
        @test showable(MIME"text/html"(), Drawings(()))
        @test isempty(repr(MIME"text/html"(), Drawings(())))
        @test !showable(MIME"text/html"(), Drawings((png_drawing, render_graph(graph; format = HtmlFormat))))
        @test !showable(MIME"text/html"(), Drawings((png_drawing, render_graph(graph; format = PdfFormat))))
        return nothing
    end

    # A notebook cell may save its file again in a later run. Without cell ids, all the cells count as one. Without run
    # indices (as in Pluto), each save counts as a later run.
    nested_test("save_again") do
        @test !is_saved_again_allowed(nothing, nothing)
        @test !is_saved_again_allowed(CellRun("a", 1), nothing)
        @test !is_saved_again_allowed(nothing, CellRun("a", 1))
        @test !is_saved_again_allowed(CellRun("a", 1), CellRun("a", 1))
        @test is_saved_again_allowed(CellRun("a", 1), CellRun("a", 2))
        @test !is_saved_again_allowed(CellRun("a", 1), CellRun("b", 2))
        @test is_saved_again_allowed(CellRun(nothing, 1), CellRun(nothing, 2))
        @test is_saved_again_allowed(CellRun("a", nothing), CellRun("a", nothing))
        @test !is_saved_again_allowed(CellRun("a", nothing), CellRun("b", nothing))
        @test current_cell_run() === nothing
        return nothing
    end

    # A request to run a cell came from a notebook if it has the cell's id (JupyterLab), or can't ask for input
    # (`jupyter nbconvert --execute`). A console's request does neither. A request without these fields counts as a
    # notebook's.
    nested_test("run_request") do
        lab_request =
            (; metadata = Dict{String, Any}("cellId" => "a"), content = Dict{String, Any}("allow_stdin" => true))
        @test is_notebook_run_request(lab_request)
        @test ijulia_cell_id(lab_request) == "a"

        nbconvert_request = (; metadata = Dict{String, Any}(), content = Dict{String, Any}("allow_stdin" => false))
        @test is_notebook_run_request(nbconvert_request)
        @test ijulia_cell_id(nbconvert_request) === nothing

        console_request = (; metadata = Dict{String, Any}(), content = Dict{String, Any}("allow_stdin" => true))
        @test !is_notebook_run_request(console_request)

        @test is_notebook_run_request(nothing)
        return nothing
    end

    # Outside a notebook the default format is a PNG. In a notebook it is a small page, or a standalone page between
    # releases of SomeGraphs.js.
    nested_test("default_format") do
        @test default_figure_format() == PngFormat
        @test notebook_figure_format("0.1.0") == HtmlFormat
        @test notebook_figure_format("0.1.0-dev") == StandaloneHtmlFormat
        return nothing
    end

    # A draw's beat allows a silence of 3 seconds, plus the draw rate for each of the draw's entries.
    nested_test("draw_rate") do
        @test default_draw_seconds_per_entry() == 0.0002
        @test_throws "invalid draw_seconds_per_entry: -1" set_figure_defaults(; draw_seconds_per_entry = -1)
        chrome =
            ExportDriver.Chrome(run(`true`), "", ReentrantLock(), nothing, 0, Dict(), String[], time(), 3.0, nothing)
        ExportDriver.heard_beat(chrome, """{"kind": "draw", "n_entries": 1000}""")
        @test isapprox(@atomic(chrome.silence_seconds), 3.2)
        set_figure_defaults(; draw_seconds_per_entry = 1 // 1000)
        try
            @test default_draw_seconds_per_entry() == 0.001
            ExportDriver.heard_beat(chrome, """{"kind": "draw", "n_entries": 1000}""")
            @test isapprox(@atomic(chrome.silence_seconds), 4.0)
        finally
            set_figure_defaults(; draw_seconds_per_entry = 0.0002)
        end
        return nothing
    end

    nested_test("image") do
        graph = distribution_graph(;
            distribution = DistributionData(; values = VectorTitledData(; vector = [0, 0, 1, 1, 1, 3])),
        )
        graph.configuration.figure.size.width = 300
        graph.configuration.figure.size.height = 200
        svg = render_graph(graph; format = SvgFormat).content
        @test startswith(svg, "<svg")
        @test occursin("width=\"300\"", svg)
        png = render_graph(graph; format = PngFormat).content
        @test png[1:4] == [0x89, 0x50, 0x4e, 0x47]

        # Both hold where the data is drawn: the SVG as attributes of its root, the PNG as text chunks.
        data = final_sizes(graph).used_data
        @test occursin(
            "<svg xmlns:sg=\"https://github.com/tanaylab/SomeGraphs.jl\" sg:data-left=\"$(data.left)\" " *
            "sg:data-top=\"$(data.top)\" sg:data-width=\"$(data.width)\" sg:data-height=\"$(data.height)\" ",
            svg,
        )
        texts = Dict{String, String}()
        position = 9
        while position <= length(png)
            length_of_data = Int(ntoh(reinterpret(UInt32, png[position:(position + 3)])[1]))
            if String(png[(position + 4):(position + 7)]) == "tEXt"
                keyword, text = split(String(png[(position + 8):(position + 7 + length_of_data)]), '\0')
                texts[keyword] = text
            end
            position += 4 + 4 + length_of_data + 4
        end
        @test texts == Dict(
            "sg:data-left" => string(data.left),
            "sg:data-top" => string(data.top),
            "sg:data-width" => string(data.width),
            "sg:data-height" => string(data.height),
        )

        @test startswith(String(render_graph(graph; format = PdfFormat).content), "%PDF-")

        # A graph which sets no size is Plotly's default size, as an interactive graph is (the PNG header's width and
        # height are its 17th to 24th bytes).
        graph.configuration.figure.size = MaybePixelSize()
        @test reinterpret(UInt32, render_graph(graph; format = PngFormat).content[17:24]) == hton.(UInt32[700, 450])

        # Unless its content needs a larger figure: here, a dendogram wider than Plotly's default width.
        heatmap = heatmap_graph(; entries = MatrixTitledData(; matrix = [0 1 2; 3 4 5]))
        heatmap.configuration.rows.dendogram_size = 800
        drawing = render_graph(heatmap; format = PngFormat)
        png = drawing.content
        sizes = drawing.sizes
        @test sizes.plot.width == 800 + 100
        @test sizes.data.width == 100
        @test reinterpret(UInt32, png[17:24]) == hton.(UInt32[sizes.figure.width, 450])
        return nothing
    end

    nested_test("html") do
        graph = distribution_graph(;
            distribution = DistributionData(; values = VectorTitledData(; vector = [0, 0, 1, 1, 1, 3])),
            figure_title = "html title",
        )
        html = render_graph(graph; format = HtmlFormat).content
        @test JSON.parse(page_element_text(html, "somegraphs-graph-message"))["message"] ==
              JSON.parse(SomeGraphsSchema.to_wire(schema_graph(graph); name = "graph")[1])
        @test page_element_text(html, "somegraphs-base-path") == "null"
        @test page_element_text(html, "somegraphs-placement-message") == "null"
        @test !occursin("id=\"somegraphs-plotly\"", html)

        mktempdir() do directory
            base_path = joinpath(directory, "graph<1>")
            save_graph(graph; format = HtmlFormat, directory = nothing, base_path)
            @test page_element_text(read(base_path * ".html", String), "somegraphs-base-path") ==
                  replace(JSON.json(base_path), "<" => "\\u003c")
            return nothing
        end

        nested_test("standalone") do
            standalone_html = render_graph(graph; format = StandaloneHtmlFormat).content
            @test occursin(read(SomeGraphs.ExportDriver.plotly_js_path(), String), standalone_html)
            @test occursin(read(SomeGraphs.Pages.BUNDLE_PATH, String), standalone_html)
            @test occursin(read(SomeGraphs.Pages.PDF_PATH, String), standalone_html)
            @test page_element_text(standalone_html, "somegraphs-fonts") == "{}"
            mktempdir() do directory
                base_path = joinpath(directory, "graph")
                save_graph(graph; format = StandaloneHtmlFormat, directory = nothing, base_path)
                @test page_element_text(read(base_path * ".standalone.html", String), "somegraphs-base-path") ==
                      JSON.json(base_path)
                return nothing
            end
            return nothing
        end

        nested_test("heatmap") do
            heatmap = heatmap_graph(; entries = MatrixTitledData(; matrix = [
                0 1 2 3;
                7 6 5 4;
                8 9 10 11;
            ]))
            heatmap.configuration.rows.order_source = SlantedOrder
            page = render_graph(heatmap; format = HtmlFormat).content
            placement_text = page_element_text(page, "somegraphs-placement-message")
            page_placement =
                SomeGraphsSchema.page_message_value(placement_text, SomeGraphsSchema.HeatmapGraphPlacement, "placement")
            placement = graph_placement(heatmap)
            @test page_placement.rows.order == placement.rows.order
            @test page_placement.columns.order == placement.columns.order
            return nothing
        end

        return nothing
    end

    nested_test("figure") do
        figure = FigureConfiguration()
        context = ValidationContext(["figure"])
        validate(context, figure)

        nested_test("margins") do
            figure.margins.left = -1
            @test_throws chomp("""
                               ArgumentError: too low figure.margins.left: -1
                               is not at least: 0
                               """) validate(context, figure)
        end

        nested_test("width") do
            figure.size.width = 0
            @test_throws chomp("""
                               ArgumentError: too low figure.size.width: 0
                               is not above: 0
                               """) validate(context, figure)
        end

        nested_test("height") do
            figure.size.height = 0
            @test_throws chomp("""
                               ArgumentError: too low figure.size.height: 0
                               is not above: 0
                               """) validate(context, figure)
        end

        nested_test("data_size") do
            figure.data_size.width = 0
            @test_throws chomp("""
                               ArgumentError: too low figure.data_size.width: 0
                               is not above: 0
                               """) validate(context, figure)
        end

        nested_test("both") do
            figure.size.height = 300
            figure.data_size.height = 200
            @test_throws chomp("""
                               ArgumentError: can't specify both figure.size.height
                               and figure.data_size.height
                               """) validate(context, figure)
        end

        nested_test("minimal_net_data_size") do
            figure.minimal_net_data_size.width = 0
            @test_throws chomp("""
                               ArgumentError: too low figure.minimal_net_data_size.width: 0
                               is not above: 0
                               """) validate(context, figure)
        end
    end

    nested_test("size") do
        size = SizesConfiguration()
        context = ValidationContext(["size"])
        validate(context, size)

        nested_test("smallest") do
            size.smallest = 0
            @test_throws chomp("""
                               ArgumentError: too low size.smallest: 0.0
                               is not above: 0
                               """) validate(context, size)
        end

        nested_test("span") do
            size.span = 0
            @test_throws chomp("""
                               ArgumentError: too low size.span: 0.0
                               is not above: 0
                               """) validate(context, size)
        end
    end

    nested_test("values_data") do
        nested_test("()") do
            values_data = VectorTitledData()
            @test values_data.vector === nothing
            @test values_data.title === nothing
        end

        nested_test("values") do
            values_data = VectorTitledData(; vector = [1, 2])
            @test values_data.vector == [1, 2]
            @test values_data.title === nothing
        end

        nested_test("title") do
            values_data = VectorTitledData(; vector = ["a", "b"], title = "Names")
            @test values_data.vector == ["a", "b"]
            @test values_data.title == "Names"
        end
    end

    nested_test("legend") do
        legend = LegendConfiguration()
        context = ValidationContext(["legend"])
        validate(context, legend)

        nested_test("shown") do
            legend.show = true
            legend.width = 100
            legend.height = 0.5
            legend.column = 2
            legend.order = 0.5
            return validate(context, legend)
        end

        nested_test("!show") do
            legend.height = 0.5
            @test_throws chomp("""
                               ArgumentError: can't specify legend.height w/o legend.show
                               """) validate(context, legend)
        end

        nested_test("~width") do
            legend.show = true
            legend.width = 0
            @test_throws chomp("""
                               ArgumentError: too low legend.width: 0
                               is not above: 0
                               """) validate(context, legend)
        end

        nested_test("~height") do
            legend.show = true
            legend.height = 1.5
            @test_throws chomp("""
                               ArgumentError: too high legend.height: 1.5
                               is not at most: 1
                               """) validate(context, legend)
        end

        nested_test("~column") do
            legend.show = true
            legend.column = 0
            @test_throws chomp("""
                               ArgumentError: too low legend.column: 0
                               is not at least: 1
                               """) validate(context, legend)
        end
    end

    nested_test("sizes") do
        sizes = SizesConfiguration()
        context = ValidationContext(["sizes"])
        validate(context, sizes)

        nested_test("fixed") do
            sizes.fixed = 2
            return validate(context, sizes)
        end

        nested_test("~fixed") do
            sizes.fixed = 0
            @test_throws chomp("""
                               ArgumentError: too low sizes.fixed: 0.0
                               is not above: 0
                               """) validate(context, sizes)
        end

        nested_test("!fixed") do
            sizes.fixed = 1
            sizes.scale.log_base = Log2Base
            @test_throws chomp("""
                               ArgumentError: can't specify both sizes.fixed
                               and sizes.scale
                               """) validate(context, sizes)
        end

        nested_test("!legend") do
            sizes.fixed = 1
            sizes.legend.show = true
            @test_throws chomp("""
                               ArgumentError: can't specify both sizes.fixed
                               and sizes.legend.show
                               """) validate(context, sizes)
        end

        nested_test("~percent") do
            sizes.scale.percent = true
            @test_throws chomp("""
                               ArgumentError: unsupported sizes.scale.percent
                               (sizes are not shown as percents)
                               """) validate(context, sizes)
        end

        nested_test("~ticks_digits") do
            sizes.scale.ticks_digits = 2
            @test_throws chomp("""
                               ArgumentError: unsupported sizes.scale.ticks_digits
                               (sizes are shown without ticks)
                               """) validate(context, sizes)
        end

        nested_test("range") do
            sizes.scale.minimum = 0
            sizes.scale.maximum = 0
            @test_throws chomp("""
                               ArgumentError: range low limit sizes.scale.minimum: 0.0
                               is not below high limit sizes.scale.maximum: 0.0
                               """) validate(context, sizes)
        end

        nested_test("~log_regularization") do
            sizes.scale.log_regularization = 1
            @test_throws "ArgumentError: non-zero non-log sizes.scale.log_regularization: 1" validate(context, sizes)
        end

        nested_test("log_regularization") do
            sizes.scale.log_base = Log2Base
            sizes.scale.log_regularization = -1
            @test_throws chomp("""
                               ArgumentError: too low sizes.scale.log_regularization: -1.0
                               is not at least: 0
                               """) validate(context, sizes)
        end

        nested_test("log_regularization+minimum") do
            sizes.scale.log_base = Log2Base
            sizes.scale.log_regularization = 1

            sizes.scale.minimum = -3
            @test_throws chomp("""
                               ArgumentError: too low sizes.scale.(minimum + log_regularization): -2.0
                               is not above: 0
                               """) validate(context, sizes)

            sizes.scale.minimum = 2
            return validate(context, sizes)
        end

        nested_test("log_regularization+maximum") do
            sizes.scale.log_base = Log2Base
            sizes.scale.log_regularization = 1

            sizes.scale.maximum = -3
            @test_throws chomp("""
                               ArgumentError: too low sizes.scale.(maximum + log_regularization): -2.0
                               is not above: 0
                               """) validate(context, sizes)

            sizes.scale.maximum = 2
            return validate(context, sizes)
        end

        nested_test("smallest") do
            sizes.smallest = 0
            @test_throws chomp("""
                               ArgumentError: too low sizes.smallest: 0.0
                               is not above: 0
                               """) validate(context, sizes)
        end

        nested_test("span") do
            sizes.span = 0
            @test_throws chomp("""
                               ArgumentError: too low sizes.span: 0.0
                               is not above: 0
                               """) validate(context, sizes)
        end
    end

    nested_test("axis") do
        axis = AxisConfiguration()
        context = ValidationContext(["axis"])
        validate(context, axis)

        nested_test("range") do
            axis.scale.minimum = 0
            axis.scale.maximum = 0
            @test_throws chomp("""
                               ArgumentError: range low limit axis.scale.minimum: 0.0
                               is not below high limit axis.scale.maximum: 0.0
                               """) validate(context, axis)
        end

        nested_test("position") do
            nested_test("!value") do
                axis.position = ValuePosition
                @test_throws "ArgumentError: must specify axis.position_value for a ValuePosition" validate(
                    context,
                    axis,
                )
            end

            nested_test("~value") do
                axis.position_value = 1
                @test_throws "ArgumentError: can't specify axis.position_value w/o a ValuePosition" validate(
                    context,
                    axis,
                )
            end

            nested_test("~finite") do
                axis.position = ValuePosition
                axis.position_value = Inf
                @test_throws "ArgumentError: non-finite axis.position_value: Inf" validate(context, axis)
            end
        end

        nested_test("~log_regularization") do
            axis.scale.log_regularization = 1
            @test_throws "ArgumentError: non-zero non-log axis.scale.log_regularization: 1" validate(context, axis)
        end

        nested_test("ticks_digits") do
            axis.scale.ticks_digits = -1
            @test_throws chomp("""
                               ArgumentError: too low axis.scale.ticks_digits: -1
                               is not at least: 0
                               """) validate(context, axis)

            axis.scale.ticks_digits = 2
            for log_base in (nothing, Log2Base, Log10Base)
                axis.scale.log_base = log_base
                validate(context, axis)
            end
            return nothing
        end

        nested_test("log_regularization") do
            axis.scale.log_base = Log10Base
            axis.scale.log_regularization = -1
            @test_throws chomp("""
                               ArgumentError: too low axis.scale.log_regularization: -1.0
                               is not at least: 0
                               """) validate(context, axis)
        end

        nested_test("log_regularization+minimum") do
            axis.scale.log_base = Log10Base
            axis.scale.log_regularization = 1

            axis.scale.minimum = -3
            @test_throws chomp("""
                               ArgumentError: too low axis.scale.(minimum + log_regularization): -2.0
                               is not above: 0
                               """) validate(context, axis)

            axis.scale.minimum = 2
            return validate(context, axis)
        end

        nested_test("log_regularization+maximum") do
            axis.scale.log_base = Log10Base
            axis.scale.log_regularization = 1

            axis.scale.maximum = -3
            @test_throws chomp("""
                               ArgumentError: too low axis.scale.(maximum + log_regularization): -2.0
                               is not above: 0
                               """) validate(context, axis)

            axis.scale.maximum = 2
            return validate(context, axis)
        end

        nested_test("ticks_angle") do
            axis.ticks_angle = 91
            @test_throws chomp("""
                               ArgumentError: too high axis.ticks_angle: 91.0
                               is not at most: 90
                               """) validate(context, axis)

            axis.ticks_angle = -91
            @test_throws chomp("""
                               ArgumentError: too low axis.ticks_angle: -91.0
                               is not at least: -90
                               """) validate(context, axis)
        end
    end

    nested_test("line") do
        line = LineConfiguration()
        context = ValidationContext(["line"])
        validate(context, line)

        nested_test("width") do
            line.width = 0
            @test_throws chomp("""
                               ArgumentError: too low line.width: 0.0
                               is not above: 0
                               """) validate(context, line)
        end

        nested_test("color") do
            line.color = "Oobleck"
            @test_throws "ArgumentError: invalid line.color: Oobleck" validate(context, line)
        end
    end

    nested_test("band") do
        axis = AxisConfiguration()
        band = BandConfiguration()
        context = ValidationContext(["root", "band"])
        validate(context, some_graphs_value(band), some_graphs_value(axis))

        nested_test("offsets") do
            axis.scale.log_base = Log2Base
            band.offset = -1
            @test_throws chomp("""
                               ArgumentError: too low root.band.offset: -1.0
                               is not above: 0
                               """) validate(context, some_graphs_value(band), some_graphs_value(axis))
        end

        nested_test("line") do
            band.line.width = 0
            @test_throws chomp("""
                               ArgumentError: too low root.band.line.width: 0.0
                               is not above: 0
                               """) validate(context, some_graphs_value(band), some_graphs_value(axis))
        end
    end

    nested_test("bands") do
        axis = AxisConfiguration()
        bands = BandsConfiguration()
        context = ValidationContext(["root", "bands"])
        validate(context, some_graphs_value(bands), some_graphs_value(axis))

        nested_test("low") do
            bands.low.line.width = 0
            @test_throws chomp("""
                               ArgumentError: too low root.bands.low.line.width: 0.0
                               is not above: 0
                               """) validate(context, some_graphs_value(bands), some_graphs_value(axis))
        end

        nested_test("fill") do
            bands.middle.line.is_filled = true

            nested_test("!high") do
                bands.low.offset = 0
                @test_throws (
                    "graph.configuration.bands.middle.line.is_filled " *
                    "requires graph.configuration.bands.high.offset " *
                    "or graph.data.bands.high_offset"
                ) SomeGraphs.Utilities.validate_graph_bands(
                    "bands",
                    some_graphs_value(bands),
                    some_graphs_value(BandsData()),
                    some_graphs_value(AxisConfiguration()),
                )
            end

            nested_test("!low") do
                bands.high.offset = 0
                @test_throws (
                    "graph.configuration.bands.middle.line.is_filled " *
                    "requires graph.configuration.bands.low.offset " *
                    "or graph.data.bands.low_offset"
                ) SomeGraphs.Utilities.validate_graph_bands(
                    "bands",
                    some_graphs_value(bands),
                    some_graphs_value(BandsData()),
                    some_graphs_value(AxisConfiguration()),
                )
            end
        end

        nested_test("middle") do
            bands.middle.line.width = 0
            @test_throws chomp("""
                               ArgumentError: too low root.bands.middle.line.width: 0.0
                               is not above: 0
                               """) validate(context, some_graphs_value(bands), some_graphs_value(axis))
        end

        nested_test("high") do
            bands.high.line.width = 0
            @test_throws chomp("""
                               ArgumentError: too low root.bands.high.line.width: 0.0
                               is not above: 0
                               """) validate(context, some_graphs_value(bands), some_graphs_value(axis))
        end

        nested_test("low-middle") do
            bands.low.offset = 0
            bands.middle.offset = 0
            @test_throws chomp("""
                               ArgumentError: range low limit root.bands.low.offset: 0.0
                               is not below high limit root.bands.middle.offset: 0.0
                               """) validate(context, some_graphs_value(bands), some_graphs_value(axis))
        end

        nested_test("middle-high") do
            bands.middle.offset = 0
            bands.high.offset = 0
            @test_throws chomp("""
                               ArgumentError: range low limit root.bands.middle.offset: 0.0
                               is not below high limit root.bands.high.offset: 0.0
                               """) validate(context, some_graphs_value(bands), some_graphs_value(axis))
        end

        nested_test("low-high") do
            bands.low.offset = 0
            bands.high.offset = 0
            @test_throws chomp("""
                               ArgumentError: range low limit root.bands.low.offset: 0.0
                               is not below high limit root.bands.high.offset: 0.0
                               """) validate(context, some_graphs_value(bands), some_graphs_value(axis))
        end
    end

    nested_test("palette") do
        palette = [(0, "red"), (0.5, "green"), (1, "blue")]

        nested_test("r") do
            return test_same_palette(
                SomeGraphs.Common.reverse_colors_scale(palette),
                [(0, "blue"), (0.5, "green"), (1, "red")],
            )
        end

        nested_test("z") do
            return test_same_palette(
                SomeGraphs.Common.zero_colors_scale(palette, 0.2, 0.4),
                [(0.0, "white"), (0.2 - 1e-6, "white"), (0.2, "#7C7300"), (1 / 3, "green"), (1.0, "blue")],
            )
        end

        nested_test("c") do
            return test_same_palette(
                SomeGraphs.Common.center_colors_scale(palette, 0.2, 0.4),
                [
                    (0, "red"),
                    (0.4, "#AA6500"),
                    (0.4 + 1e-6, "white"),
                    (0.6 - 1e-6, "white"),
                    (0.6, "#0065AA"),
                    (1, "blue"),
                ],
            )
        end

        nested_test("o") do
            return test_same_palette(
                SomeGraphs.Common.overflow_colors_scale(palette, 0.2, "magenta"),
                [(0, "red"), (0.4, "green"), (0.8, "blue"), (0.8 + 1e-6, "magenta"), (1, "magenta")],
            )
        end

        nested_test("u") do
            return test_same_palette(
                SomeGraphs.Common.underflow_colors_scale(palette, 0.2, "magenta"),
                [(0, "magenta"), (0.2 - 1e-6, "magenta"), (0.2, "red"), (0.6, "green"), (1, "blue")],
            )
        end

        nested_test("segment") do
            @test SomeGraphs.Common.palette_segment(palette, 0) == ("red", "red", 0.0)
            @test SomeGraphs.Common.palette_segment(palette, 0.25) == ("red", "green", 0.5)
            @test SomeGraphs.Common.palette_segment(palette, 0.5) == ("green", "green", 0.0)
            @test SomeGraphs.Common.palette_segment(palette, 0.75) == ("green", "blue", 0.5)
            @test SomeGraphs.Common.palette_segment(palette, 1) == ("blue", "blue", 0.0)
        end

        nested_test("interpolate") do
            @test SomeGraphs.Common.interpolate_color(palette, 0) == "#FF0000"
            @test SomeGraphs.Common.interpolate_color(palette, 1) == "#0000FF"
        end

        # Plotly blends linearly in RGB, rounding each channel up at half: (255 + 0) / 2 is 128.
        nested_test("plotly") do
            plotly_color = SomeGraphs.Utilities.plotly_continuous_color
            @test plotly_color(palette, 0.25; range = Range(; minimum = 0, maximum = 1)) == "#804000"
            @test plotly_color([(0, "blue"), (1, "red")], 15; range = Range(; minimum = 10, maximum = 20)) == "#800080"
            @test plotly_color(palette, -1; range = Range(; minimum = 0, maximum = 1)) == "#ff0000"
            @test plotly_color(palette, 2; range = Range(; minimum = 0, maximum = 1)) == "#0000ff"
        end

        # Plotly widens an empty range by 0.5 on each side, and picks its default scale by the range's sign.
        nested_test("plotly_default") do
            @test SomeGraphs.Utilities.plotly_colors_range(Range(; minimum = 2, maximum = 2)) == (1.5, 2.5)
            @test SomeGraphs.Utilities.plotly_default_colors_scale_name(Range(; minimum = 0, maximum = 1)) == "Reds"
            @test SomeGraphs.Utilities.plotly_default_colors_scale_name(Range(; minimum = -1, maximum = 1)) == "RdBu"
            @test SomeGraphs.Utilities.plotly_default_colors_scale_name(Range(; minimum = -2, maximum = -1)) == "Blues"
        end

        # The named scales have plotly.js's stops, which aren't always evenly spaced.
        nested_test("named") do
            @test SomeGraphs.Common.JULIA_COLOR_SCALES["Reds"] == [
                (0, "rgb(220,220,220)"),
                (0.2f0, "rgb(245,195,157)"),
                (0.4f0, "rgb(245,160,105)"),
                (1, "rgb(178,10,28)"),
            ]
        end

        # Julia's blend, which the layout and the converter back from the schema use.
        nested_test("categorical") do
            julia_categorical_palette = SomeGraphs.Common.julia_categorical_palette

            nested_test("()") do
                @test julia_categorical_palette(["c", "b", "a", "a", "d"]) ==
                      Dict("c" => "#8404FF", "b" => "#00DFD6", "a" => "#9AFF00", "d" => "#FF0000")
            end

            nested_test("continuous") do
                @test collect(julia_categorical_palette(["b", "a", "c"]; palette = [0 => "#000000", 1 => "#FF0000"])) ==
                      ["a" => "#9C0000", "b" => "#D50000", "c" => "#FF0000"]
            end

            # The empty value takes none of the palette's colors, and comes last.
            nested_test("empty") do
                nested_test("()") do
                    @test collect(julia_categorical_palette(["c", "", "a"])) ==
                          ["a" => "#00DFD6", "c" => "#FF0000", "" => EMPTY_CATEGORY_COLOR]
                end

                nested_test("color") do
                    @test julia_categorical_palette(["c", "", "a"]; empty_color = "black")[""] == "black"
                end

                nested_test("!color") do
                    @test_throws "empty value for categorical_palette without an empty_color" julia_categorical_palette(
                        ["c", "", "a"];
                        empty_color = nothing,
                    )
                end
            end
        end

        # The converter back from the schema expands a computed palette by Julia's blend.
        nested_test("computed") do
            some_graphs_value = SomeGraphs.SchemaConverter.some_graphs_value

            nested_test("()") do
                @test some_graphs_value(categorical_palette(["c", "b", "a", "a", "d"])) ==
                      Dict("c" => "#8404FF", "b" => "#00DFD6", "a" => "#9AFF00", "d" => "#FF0000")
            end

            # A color scale given by its values is stretched to be from 0 to 1.
            nested_test("continuous") do
                computed_palette = categorical_palette(["b", "a", "c"]; palette = [0 => "#000000", 10 => "#FF0000"])
                @test collect(some_graphs_value(computed_palette)) ==
                      ["a" => "#9C0000", "b" => "#D50000", "c" => "#FF0000"]
            end
        end
    end

    nested_test("colors") do
        colors = ColorsConfiguration()
        context = ValidationContext(["colors"])
        validate(context, colors)

        nested_test("fixed") do
            nested_test("()") do
                colors.fixed = "red"
                return validate(context, colors)
            end

            nested_test("invalid") do
                colors.fixed = "Oobleck"
                @test_throws "ArgumentError: invalid colors.fixed: Oobleck" validate(context, colors)
            end

            nested_test("legend") do
                colors.fixed = "red"
                colors.legend.show = true
                @test_throws chomp("""
                                   ArgumentError: can't specify both colors.fixed
                                   and colors.legend.show
                                   """) validate(context, colors)
            end

            nested_test("precent") do
                colors.fixed = "red"
                colors.scale.percent = true
                @test_throws chomp("""
                                   ArgumentError: can't specify both colors.fixed
                                   and any of colors.scale.(minimum,maximum,log_base,percent)
                                   """) validate(context, colors)
            end

            nested_test("palette") do
                colors.fixed = "red"
                colors.palette = "Viridis"
                @test_throws chomp("""
                                   ArgumentError: can't specify both colors.fixed
                                   and colors.palette
                                   """) validate(context, colors)
            end
        end

        nested_test("builtin") do
            colors.palette = "Viridis"
            validate(context, colors)

            colors.palette = "Oobleck_r"
            @test_throws "ArgumentError: invalid colors.palette: Oobleck" validate(context, colors)
        end

        nested_test("cached") do
            nested_test("()") do
                colors.palette = "Reds"
                validate(context, colors)
                return test_same_palette(
                    SomeGraphs.Common.CACHED_COLOR_SCALES["Reds"],
                    [
                        0 => "rgb(220,220,220)",
                        0.2 => "rgb(245,195,157)",
                        0.4 => "rgb(245,160,105)",
                        1 => "rgb(178,10,28)",
                    ],
                )
            end

            nested_test("r") do
                colors.palette = "Reds_r"
                validate(context, colors)
                return test_same_palette(
                    SomeGraphs.Common.CACHED_COLOR_SCALES["Reds_r"],
                    [
                        (0, "rgb(178,10,28)"),
                        (0.6, "rgb(245,160,105)"),
                        (0.8, "rgb(245,195,157)"),
                        (1, "rgb(220,220,220)"),
                    ],
                )
            end

            nested_test("z") do
                colors.palette = "Reds_z:0.2:0.4"
                validate(context, colors)
                return test_same_palette(
                    SomeGraphs.Common.CACHED_COLOR_SCALES["Reds_z:0.2:0.4"],
                    [(0, "white"), (0.2 - 1e-6, "white"), (0.2, "rgb(245,160,105)"), (1, "rgb(178,10,28)")],
                )
            end

            nested_test("c") do
                colors.palette = "RdBu_r_c:0.2:0.4"
                validate(context, colors)
                return test_same_palette(
                    SomeGraphs.Common.CACHED_COLOR_SCALES["RdBu_r_c:0.2:0.4"],
                    [
                        (0, "rgb(178,10,28)"),
                        (0.4, "#E6915A"),
                        (0.4 + 1e-6, "white"),
                        (0.6 - 1e-6, "white"),
                        (0.6, "#6380EE"),
                        (1, "rgb(5,10,172)"),
                    ],
                )
            end

            nested_test("o") do
                colors.palette = "Reds_o:0.2:magenta"
                validate(context, colors)
                return test_same_palette(
                    SomeGraphs.Common.CACHED_COLOR_SCALES["Reds_o:0.2:magenta"],
                    [
                        (0, "rgb(220,220,220)"),
                        (0.16, "rgb(245,195,157)"),
                        (0.32, "rgb(245,160,105)"),
                        (0.8, "rgb(178,10,28)"),
                        (0.8 + 1e-6, "magenta"),
                        (1, "magenta"),
                    ],
                )
            end

            nested_test("u") do
                colors.palette = "Reds_u:0.2:magenta"
                validate(context, colors)
                return test_same_palette(
                    SomeGraphs.Common.CACHED_COLOR_SCALES["Reds_u:0.2:magenta"],
                    [
                        (0, "magenta"),
                        (0.2 - 1e-6, "magenta"),
                        (0.2, "rgb(220,220,220)"),
                        (0.36, "rgb(245,195,157)"),
                        (0.52, "rgb(245,160,105)"),
                        (1.0, "rgb(178,10,28)"),
                    ],
                )
            end

            nested_test("invalid") do
                colors.palette = "Reds_z:0.2:magenta"
                @test_throws "ArgumentError: invalid colors.palette: Reds_z:0.2:magenta" validate(context, colors)
            end
        end

        nested_test("order") do
            colors.palette = [0 => "red", 1 => "green", 1 => "blue", 0 => "red"]
            @test_throws chomp("""
                               ArgumentError: palette value colors.palette[3].value: 1
                               is above value colors.palette[4].value: 0
                               """) validate(context, colors)
        end

        nested_test("color") do
            colors.palette = [0 => "red", 1 => "green", 1 => "Oobleck"]
            @test_throws "ArgumentError: invalid colors.palette[3].color: Oobleck" validate(context, colors)
        end

        nested_test("range") do
            colors.palette = [0 => "red", 0 => "green", 0 => "blue"]
            @test_throws chomp("""
                               ArgumentError: range low limit colors.palette[1].value: 0
                               is not below high limit colors.palette[end].value: 0
                               """) validate(context, colors)
        end

        nested_test("log_regularization+cmin") do
            colors.palette = [0 => "red", 1 => "green", 1 => "blue"]
            colors.scale.log_base = Log10Base
            @test_throws chomp("""
                               ArgumentError: too low colors.(palette[1].value + scale.log_regularization): 0.0
                               is not above: 0
                               """) validate(context, colors)

            colors.scale.log_regularization = 1
            return validate(context, colors)
        end

        nested_test("categorical") do
            nested_test("()") do
                colors.palette = Dict(["foo" => "red", "bar" => "green"])
                return validate(context, colors)
            end

            nested_test("empty") do
                colors.palette = Dict{String, String}()
                @test_throws "ArgumentError: empty dict colors.palette" validate(context, colors)
            end

            nested_test("invalid") do
                colors.palette = Dict(["baz" => "Oobleck"])
                @test_throws "ArgumentError: invalid colors.palette[baz].color: Oobleck" validate(context, colors)
            end

            nested_test("percent") do
                colors.palette = Dict(["foo" => "red", "bar" => "green"])
                colors.scale.percent = true
                @test_throws chomp("""
                                   ArgumentError: can't specify both categorical colors.palette
                                   and any of colors.scale.(minimum,maximum,log_base,percent)
                                   """) validate(context, colors)
            end
        end

        nested_test("automatic") do
            nested_test("()") do
                colors.palette = AutomaticColors(; empty_color = "black")
                return validate(context, colors)
            end

            nested_test("!empty_color") do
                colors.palette = AutomaticColors(; empty_color = nothing)
                return validate(context, colors)
            end

            nested_test("invalid") do
                colors.palette = AutomaticColors(; empty_color = "Oobleck")
                @test_throws "ArgumentError: invalid colors.palette.empty_color: Oobleck" validate(context, colors)
            end
        end
    end
end
