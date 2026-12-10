# The version of `playwright-core` which drives the browser in `browser.js`.
const PLAYWRIGHT_VERSION = "1.65.2"

# The most renders Plotly may make for one gesture (and the script's response to it) before it counts as a loop.
const MAX_GESTURE_RENDERS = 20

# The conda environment which holds the libraries Playwright's Chromium lacks on our machines (`libatk-bridge-2.0` and
# `libgbm`). A machine without it runs the browser with its own libraries.
const BROWSER_LIBRARIES_ENVIRONMENT = "metacells-notebook"

# A command running Node's `arguments`, with Node's directory first in the `PATH` (so `npm` finds it).
function node_command(arguments::Cmd)::Cmd
    node = NodeJS_22_jll.node()
    return addenv(`$(node) $(arguments)`, "PATH" => dirname(node.exec[1]) * ":" * ENV["PATH"])
end

# The directory of a Node project holding `playwright-core` (at the `PLAYWRIGHT_VERSION`), in a scratch space of
# SomeGraphs. It is made the first time, and Playwright's headless Chromium is installed (once per machine) each time.
# Several test runners may make it at once, so each installs into a directory of its own, then moves the installed
# modules into place in one rename; a runner which loses the race discards its own.
function playwright_directory()::String
    directory = SomeGraphs.Common.Scratch.get_scratch!(SomeGraphs, "playwright-$(PLAYWRIGHT_VERSION)")
    modules_directory = joinpath(directory, "node_modules")
    if !isdir(joinpath(modules_directory, "playwright-core"))
        staging_directory = mktempdir(directory)
        package = "playwright-core@$(PLAYWRIGHT_VERSION)"
        run(node_command(`$(NodeJS_22_jll.npm) install --no-audit --no-fund --prefix $(staging_directory) $(package)`))
        try
            mv(joinpath(staging_directory, "node_modules"), modules_directory)
        catch
            @assert isdir(joinpath(modules_directory, "playwright-core"))
        end
        rm(staging_directory; recursive = true)
    end
    run(node_command(`$(joinpath(modules_directory, "playwright-core", "cli.js")) install --only-shell chromium`))
    return directory
end

# The directory of the libraries of the conda environment named `BROWSER_LIBRARIES_ENVIRONMENT`, if conda (`CONDA_EXE`)
# has it.
function browser_libraries_directory()::Maybe{String}
    conda = get(ENV, "CONDA_EXE", nothing)
    if conda === nothing
        return nothing
    end
    for prefix in JSON.parse(read(`$(conda) env list --json`, String))["envs"]
        if basename(prefix) == BROWSER_LIBRARIES_ENVIRONMENT
            return joinpath(prefix, "lib")
        end
    end
    return nothing
end

# The result of each family of gestures on the page of a `graph` in a headless Chromium (see `browser.js`). The browser
# is given the libraries of the `BROWSER_LIBRARIES_ENVIRONMENT`, if conda has it.
function browser_gestures(graph::Graph)::Vector{Dict{String, Any}}
    page_path = tempname() * ".html"
    save_graph(graph, page_path)
    plotly_path = SomeGraphs.Common.plotly_js_path()
    command = node_command(`$(joinpath(@__DIR__, "browser.js")) $(playwright_directory()) $(plotly_path) $(page_path)`)
    libraries = browser_libraries_directory()
    if libraries !== nothing
        command = addenv(command, "LD_LIBRARY_PATH" => libraries)
    end
    results = [JSON.parse(line) for line in split(read(command, String), "\n") if !isempty(line)]
    if length(results) == 1 && haskey(results[1], "launch_error")
        error(
            "can't launch the browser: $(results[1]["launch_error"])\n" *
            "if it lacks libraries (e.g. libatk-bridge-2.0, libgbm), the conda environment " *
            "$(BROWSER_LIBRARIES_ENVIRONMENT) may provide them",
        )
    end
    return results
end

# Test the result of each family of gestures on the page of a `graph` in a browser: each takes effect (a reset brings
# back the ranges of the loaded page), holds, doesn't loop, and raises no page error. A page has a legend click only if
# it `has_legend`, and a box selection only if it `has_selection`.
function test_browser_gestures(graph::Graph; has_legend::Bool, has_selection::Bool)::Nothing
    results = browser_gestures(graph)
    expected_gestures = ["box_zoom", "wheel", "pan", "double_click", "reset_axes", "autoscale", "resize"]
    if has_legend
        push!(expected_gestures, "legend_click")
    end
    if has_selection
        push!(expected_gestures, "box_select")
    end
    @test sort!([result["gesture"] for result in results]) == sort!(expected_gestures)
    failures = String[]
    for result in results
        gesture = result["gesture"]
        if !isempty(result["errors"])
            push!(failures, "$(gesture): page errors: $(join(result["errors"], "; "))")
        end
        if !result["held"]
            push!(failures, "$(gesture): didn't hold")
        end
        if result["renders"] > MAX_GESTURE_RENDERS
            push!(failures, "$(gesture): $(result["renders"]) renders")
        end
        if result["is_reset"] && !result["did_reset"]
            push!(failures, "$(gesture): didn't reset")
        end
        if !result["took_effect"]
            push!(failures, "$(gesture): took no effect")
        end
    end
    @test failures == []
    return nothing
end

nested_test("browser") do
    nested_test("points") do
        test_browser_gestures(interactions_points_graph(); has_legend = true, has_selection = true)
        return nothing
    end

    nested_test("heatmap") do
        test_browser_gestures(interactions_heatmap_graph(); has_legend = false, has_selection = true)
        return nothing
    end

    # Plotly gives these distributions no selection button.
    nested_test("distributions") do
        test_browser_gestures(interactions_distributions_graph(); has_legend = false, has_selection = false)
        return nothing
    end
end
