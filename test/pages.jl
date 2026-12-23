# The fixture of SomeGraphs.js's pages: each case fills a template, and gives the exact page.
nested_test("pages") do
    fixtures_directory = joinpath(@__DIR__, "fixtures", "pages")
    for file_name in readdir(fixtures_directory)
        nested_test(chop(file_name; tail = length(".json"))) do
            fixture = JSON.parse(read(joinpath(fixtures_directory, file_name), String))
            inputs = fixture["inputs"]
            graph_buffers = [SomeGraphs.Pages.Base64.base64decode(buffer) for buffer in inputs["graph"]["buffers"]]
            graph = SomeGraphsSchema.from_wire(SomeGraphsSchema.Graph, inputs["graph"]["json"], graph_buffers)
            graph_message = SomeGraphs.Images.page_message(inputs["graph"]["json"], graph_buffers)
            placement = inputs["placement"]
            placement_message = if placement === nothing
                nothing
            else
                placement_buffers = [SomeGraphs.Pages.Base64.base64decode(buffer) for buffer in placement["buffers"]]
                SomeGraphs.Images.page_message(placement["json"], placement_buffers)
            end
            fonts_bytes = Dict(url => SomeGraphs.Pages.Base64.base64decode(text) for (url, text) in inputs["fonts"])
            page = SomeGraphs.Pages.page_html(
                inputs["template"],
                graph,
                graph_message;
                placement_message,
                notebook_part = inputs["notebook_part"],
                title = inputs["title"],
                base_path = inputs["base_path"],
                plotly = inputs["plotly"],
                bundle = inputs["bundle"],
                pdf = inputs["pdf"],
                subset = inputs["subset"],
                fonts_bytes,
            )
            @test page == fixture["expected"]
            return nothing
        end
    end

    # A control character in a base path, which the fixtures do not have.
    nested_test("control_character") do
        @test SomeGraphs.Pages.json_string("a\x01b") == "\"a\\u0001b\""
        return nothing
    end

    return nothing
end
