# The sizes of a drawing of the notebook outputs' fixture, whose figure is of the `figure_size`. The display reads only
# the figure's size.
function fixture_sizes(figure_size::Maybe{AbstractDict})::Maybe{SomeGraphsSchema.GraphSizes}
    if figure_size === nothing
        return nothing
    else
        width = figure_size["width"]
        height = figure_size["height"]
        figure = SomeGraphsSchema.PixelSize(; width, height)
        rectangle = SomeGraphsSchema.PixelRectangle(; left = 0, top = 0, width, height)
        return SomeGraphsSchema.GraphSizes(;
            figure,
            plot = rectangle,
            data = rectangle,
            used_data = rectangle,
            net_data = figure,
            minimal = figure,
        )
    end
end

# A drawing of the notebook outputs' fixture. Its content is in base64 for a PNG or a PDF.
function fixture_drawing(json::AbstractDict)::Drawing
    format = getfield(SomeGraphs, Symbol(json["format"]))
    content = if format == PngFormat || format == PdfFormat
        Base64.base64decode(json["content"])
    else
        String(json["content"])
    end
    notebook_png_json = json["notebook_png"]
    notebook_png = if notebook_png_json === nothing
        nothing
    else
        Drawing(;
            format = PngFormat,
            content = Base64.base64decode(notebook_png_json["content"]),
            sizes = fixture_sizes(notebook_png_json["figure_size"]),
            graph_kind = "PointsGraph",
        )
    end
    return Drawing(;
        format,
        content,
        sizes = fixture_sizes(json["figure_size"]),
        graph_kind = "PointsGraph",
        _notebook_png = notebook_png,
        _notebook_page = json["notebook_page"],
    )
end

# The outputs of a `value` in a notebook, which shows it in each MIME type it is showable in, as each one's MIME type
# and text. The text of an image in bytes is in base64.
function notebook_outputs(value::Union{Drawing, Drawings})::Vector{Tuple{String, String}}
    outputs = Tuple{String, String}[]
    for mime_type in ("image/png", "image/svg+xml", "text/html")
        if showable(MIME(mime_type), value)
            output = repr(MIME(mime_type), value)
            push!(outputs, (mime_type, output isa Vector{UInt8} ? Base64.base64encode(output) : output))
        end
    end
    return outputs
end

# The fixture of SomeGraphs.js's notebook outputs: each case is the value of a cell, a drawing or some drawings, and
# gives its one output, or none if it shows only as plain text.
nested_test("notebook_outputs") do
    fixtures_directory = joinpath(@__DIR__, "fixtures", "notebook_outputs")
    for file_name in readdir(fixtures_directory)
        nested_test(chop(file_name; tail = length(".json"))) do
            fixture = JSON.parse(read(joinpath(fixtures_directory, file_name), String))
            inputs = fixture["inputs"]
            value = if haskey(inputs, "drawing")
                fixture_drawing(inputs["drawing"])
            else
                Drawings(Drawing[fixture_drawing(drawing) for drawing in inputs["drawings"]])
            end
            expected = fixture["expected"]["output"]
            if expected === nothing
                @test isempty(notebook_outputs(value))
            else
                @test notebook_outputs(value) == [(expected["mime_type"], expected["text"])]
            end
            return nothing
        end
    end
    return nothing
end
