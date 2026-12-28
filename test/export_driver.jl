# The reference test of the export drivers (see "The reference test" in SomeGraphs.js's usage page). The test page is
# beside the export page, and a local HTTP server serves its font.

import Sockets

# The test page's global of its calls.
const TEST_GLOBAL = "SomeGraphsExportTest"

# How long a recovery call takes, in seconds: longer than the driver waits for a beat.
const RECOVERY_SECONDS = 10

# Serve the files of a `directory` over HTTP on 127.0.0.1. Each reply (a 404 too) allows any origin, since the page is
# a `file:` page. Return the server and its URL.
function started_font_server(directory::AbstractString)::Tuple{Sockets.TCPServer, String}
    server = Sockets.listen(Sockets.localhost, 0)
    port = Sockets.getsockname(server)[2]
    errormonitor(@async while isopen(server)
        socket = try
            Sockets.accept(server)
        catch
            break
        end
        serve_file(socket, directory)
    end)
    return (server, "http://127.0.0.1:$(port)")
end

function serve_file(socket::Sockets.TCPSocket, directory::AbstractString)::Nothing
    request_path = split(readline(socket))[2]
    while !isempty(readline(socket))
    end
    path = joinpath(directory, basename(request_path))
    if isfile(path)
        status = "200 OK"
        body = read(path)
    else
        status = "404 Not Found"
        body = UInt8[]
    end
    write(
        socket,
        "HTTP/1.1 $(status)\r\n" *
        "Access-Control-Allow-Origin: *\r\n" *
        "Content-Type: font/woff2\r\n" *
        "Content-Length: $(length(body))\r\n" *
        "Connection: close\r\n\r\n",
        body,
    )
    close(socket)
    return nothing
end

# The `text` with every character but the unreserved ones escaped, as JavaScript's `encodeURIComponent`.
function uri_escaped(text::AbstractString)::String
    return join(
        if isascii(character) && (isletter(character) || isdigit(character) || character in "-_.~")
            character
        else
            "%" * uppercase(string(UInt8(character); base = 16, pad = 2))
        end for character in text
    )
end

# The reply of a case, as the test passes it to `check`: the call's reply, or the error which the driver raised.
function case_reply(case::AbstractDict)::Any
    try
        return export_call(case["call"], case["arguments"])
    catch error
        if error isa ArgumentError
            kind = "invalid_graph"
        elseif error isa Base.IOError
            kind = "font_load"
        else
            kind = "internal"  # UNTESTED
        end
        return Dict("error" => Dict("kind" => kind, "message" => error.msg))
    end
end

# Whether a process of Chrome with a `profile_directory` still runs.
function is_chrome_running(profile_directory::AbstractString)::Bool
    return success(`pgrep -f -- $(profile_directory)`)
end

# Make a recovery call of the test page, which must warn once and then raise, leaving no process of its Chromes. If
# `is_crashing`, crash the tab of each Chrome as its call runs.
function check_recovery(call_name::AbstractString, cause::AbstractString; is_crashing::Bool = false)::Nothing
    profile_directories = String[]
    is_done = Ref(false)
    watcher = @async while !is_done[]
        chrome = ExportDriver.CHROME[]
        if chrome !== nothing && !(chrome.profile_directory in profile_directories)
            push!(profile_directories, chrome.profile_directory)
            if is_crashing
                sleep(0.5)
                try
                    ExportDriver.send_command(chrome, "Page.crash")
                catch
                end
            end
        end
        sleep(0.01)
    end
    failure = nothing
    @test_logs (:warn, "the call $(call_name) failed ($(cause)), so it is made again in a new Chrome") begin
        failure = try
            export_call(call_name, [RECOVERY_SECONDS]; global_name = TEST_GLOBAL)
        catch error
            error
        end
    end
    is_done[] = true
    wait(watcher)
    @test failure isa ErrorException
    @test failure.msg == "the call $(call_name) failed twice: $(cause)"
    @test length(profile_directories) == 2
    sleep(1)
    @test !any(is_chrome_running, profile_directories)
    @test !isempty(export_call("cases", []; global_name = TEST_GLOBAL))
    return nothing
end

# The directory of the pages of examples, with the manual's assets/ beside them.
const EXAMPLES_DIRECTORY = mktempdir()

cp(joinpath(dirname(@__DIR__), "src", "assets"), joinpath(EXAMPLES_DIRECTORY, "assets"))

# The HTML lines of a vendored file of examples.
function vendored_html_lines(name::AbstractString)::Vector{String}
    markdown = read(joinpath(dirname(@__DIR__), "vendored", "examples", "$(name).md"), String)
    return [String(line) for line in split(markdown, "\n") if startswith(line, "<")]
end

# The HTML lines of the example of the points' examples whose name is `name`: its element and its graph.
function points_example_lines(name::AbstractString)::Vector{String}
    return filter(line -> occursin("id=\"somegraphs-example-points-$(name)", line), vendored_html_lines("points"))
end

# Write a page of examples with the `lines` in its body, followed by the loader of the manual's examples. Return its
# path.
function write_examples_page(name::AbstractString, lines::AbstractVector{<:AbstractString})::String
    path = joinpath(EXAMPLES_DIRECTORY, "$(name).html")
    head = ["<!DOCTYPE html>", "<html>", "<head>", "<meta charset=\"utf-8\">", "</head>", "<body>"]
    write(path, join([head..., lines..., vendored_html_lines("loader")..., "</body>", "</html>", ""], "\n"))
    return path
end

nested_test("export_driver") do
    page_directory = mktempdir()
    for directory in (ExportDriver.export_page_directory(), joinpath(@__DIR__, "export"))
        for name in readdir(directory)
            cp(joinpath(directory, name), joinpath(page_directory, name); follow_symlinks = true)
        end
    end
    server, server_url = started_font_server(page_directory)
    font_url = uri_escaped("$(server_url)/somegraphs.export_test.woff2")
    page_url = "file://$(page_directory)/somegraphs.export_test.html#font_url=$(font_url)"

    try
        nested_test("cases") do
            start_export_driver(; page_url)
            cases = export_call("cases", []; global_name = TEST_GLOBAL)
            @test [case["name"] for case in cases] == [
                "compile",
                "render_graph_png",
                "render_graph_svg",
                "render_graph_pdf",
                "render_heatmap_png",
                "place_heatmap",
                "render_figure_png",
                "invalid_graph",
                "missing_font",
                "validate",
                "validate_invalid",
            ]
            for case in cases
                @test export_call("check", [case["name"], case_reply(case)]; global_name = TEST_GLOBAL) == []
            end
            return nothing
        end

        nested_test("recovery") do
            start_export_driver(; page_url)

            nested_test("hang") do
                check_recovery("hang", "no beat for 3.0 s")
                return nothing
            end

            nested_test("draw_past_limit") do
                check_recovery("draw_past_limit", "no beat for 3.0 s")
                return nothing
            end

            nested_test("crash") do
                check_recovery("slow", "the tab crashed"; is_crashing = true)
                return nothing
            end

            return nothing
        end

        nested_test("errors") do
            start_export_driver(; page_url)

            nested_test("page") do
                @test_throws ErrorException("oops") export_call(
                    "eval",
                    ["({error: {kind: 'internal', message: 'oops'}})"];
                    global_name = "window",
                )
                return nothing
            end

            nested_test("script") do
                @test_throws r"no_such_call is not a function" export_call(
                    "no_such_call",
                    [];
                    global_name = TEST_GLOBAL,
                )
                return nothing
            end

            nested_test("devtools") do
                @test_throws r"^the DevTools command No.such_command failed: " ExportDriver.send_command(
                    ExportDriver.CHROME[],
                    "No.such_command",
                )
                return nothing
            end

            return nothing
        end

        nested_test("side_placement") do
            start_export_driver()
            graph = heatmap_graph(; entries = MatrixTitledData(; matrix = [
                0 1 2 3;
                7 6 5 4;
                8 9 10 11;
            ]))
            graph.configuration.rows.order_source = SlantedOrder
            schema_heatmap = schema_graph(graph)
            placement = graph_placement(graph)
            rows_placement = SomeGraphsSchema.side_placement(SomeGraphsSchema.rows_side(schema_heatmap))
            @test rows_placement.order == placement.rows.order
            columns_placement = SomeGraphsSchema.side_placement(SomeGraphsSchema.columns_side(schema_heatmap))
            @test columns_placement.order == placement.columns.order
            return nothing
        end

        nested_test("start") do
            nested_test("no_file") do
                chrome_path = joinpath(page_directory, "no_such_chrome")
                withenv("SOMEGRAPHS_CHROME" => chrome_path) do
                    @test_throws "SOMEGRAPHS_CHROME isn't the path of a file: $(chrome_path)" start_export_driver()
                    return nothing
                end
                return nothing
            end

            nested_test("exits") do
                chrome_path = Sys.which("false")
                for library_path in (nothing, page_directory)
                    withenv("SOMEGRAPHS_CHROME" => chrome_path, "SOMEGRAPHS_CHROME_LIBRARY_PATH" => library_path) do
                        @test_throws "Chrome exited as it started: $(chrome_path)" start_export_driver()
                        return nothing
                    end
                end
                return nothing
            end

            nested_test("missing_libraries") do
                ldd_output =
                    "\tlinux-vdso.so.1 (0x00007ffd)\n" *
                    "\tlibgbm.so.1 => not found\n" *
                    "\tlibdrm.so.2 => /lib64/libdrm.so.2 (0x00007f00)\n" *
                    "\tlibatspi.so.0 => not found\n"
                missing_libraries = ExportDriver.ldd_missing_libraries(ldd_output)
                @test missing_libraries == ["libgbm.so.1", "libatspi.so.0"]
                @test ExportDriver.start_failure_text("/chrome", missing_libraries, "") ==
                      "SomeGraphs can't start Chrome for static exports (PNG, SVG and PDF), " *
                      "since these system libraries are missing:\n" *
                      "    libgbm.so.1, libatspi.so.0\n" *
                      "Chrome: /chrome\n" *
                      "Either install them (find their packages with `dnf provides '*/libgbm.so.1'` on RHEL, " *
                      "or `apt-file search libgbm.so.1` on Debian),\n" *
                      "or set SOMEGRAPHS_CHROME_LIBRARY_PATH to a list of directories " *
                      "(dir1:dir2:...) which hold them.\n" *
                      "To run another Chrome, set SOMEGRAPHS_CHROME to its path."
                return nothing
            end

            return nothing
        end

        nested_test("examples") do
            nested_test("drawn") do
                @test examples_problems(write_examples_page("drawn", points_example_lines("default"))) == String[]
                return nothing
            end

            nested_test("error_box") do
                lines = [
                    """<div id="somegraphs-example-bad"></div>""",
                    """<script type="application/json" id="somegraphs-example-bad-graph">{}</script>""",
                ]
                problems = examples_problems(write_examples_page("error_box", lines))
                @test any(startswith("the example somegraphs-example-bad shows an error box: "), problems)
                @test any(startswith("an error of the page: "), problems)
                return nothing
            end

            nested_test("console_error") do
                lines = [points_example_lines("default")..., """<script>console.error("oops", 1, {});</script>"""]
                @test examples_problems(write_examples_page("console_error", lines)) ==
                      ["an error of the page: oops 1 Object"]
                return nothing
            end

            nested_test("not_drawn") do
                path = write_examples_page("not_drawn", ["""<div id="somegraphs-example-lost"></div>"""])
                @test examples_problems(path; draw_seconds = 1) ==
                      ["the example somegraphs-example-lost didn't draw in 1 s"]
                return nothing
            end

            nested_test("none") do
                @test examples_problems(write_examples_page("none", String[])) == ["no examples"]
                return nothing
            end

            return nothing
        end

        nested_test("missing_feature") do
            expected_message = r"^the browser \(\d+(\.\d+)+\) .*a feature which the test page fakes as missing"
            @test_throws expected_message start_export_driver(; page_url = "$(page_url)&missing_feature")
            return nothing
        end

    finally
        stop_export_driver()
        # A later test of the same process (e.g. of a heatmap's page) starts Chrome on the export page.
        ExportDriver.PAGE_URL[] = nothing
        close(server)
    end

    return nothing
end
