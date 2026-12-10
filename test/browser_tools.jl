# The tools for checking SomeGraphs' browser script in a headless Chromium (see `browser.js`), shared by the browser
# tests (`browser.jl`) and the full matrix of all the test pages (`browser_matrix.jl`).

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
        staging_directory = mktempdir(directory)  # UNTESTED
        package = "playwright-core@$(PLAYWRIGHT_VERSION)"  # UNTESTED
        run(  # UNTESTED
            node_command(`$(NodeJS_22_jll.npm) install --no-audit --no-fund --prefix $(staging_directory) $(package)`),
        )
        try  # UNTESTED
            mv(joinpath(staging_directory, "node_modules"), modules_directory)  # UNTESTED
        catch
            @assert isdir(joinpath(modules_directory, "playwright-core"))  # UNTESTED
        end
        rm(staging_directory; recursive = true)  # UNTESTED
    end
    run(node_command(`$(joinpath(modules_directory, "playwright-core", "cli.js")) install --only-shell chromium`))
    return directory
end

# The directory of the libraries of the conda environment named `BROWSER_LIBRARIES_ENVIRONMENT`, if conda (`CONDA_EXE`)
# has it.
function browser_libraries_directory()::Maybe{String}
    conda = get(ENV, "CONDA_EXE", nothing)
    if conda === nothing
        return nothing  # UNTESTED
    end
    for prefix in JSON.parse(read(`$(conda) env list --json`, String))["envs"]
        if basename(prefix) == BROWSER_LIBRARIES_ENVIRONMENT
            return joinpath(prefix, "lib")
        end
    end
    return nothing  # UNTESTED
end

# The result of each family of gestures on each of the pages at the `page_paths` in one headless Chromium (see
# `browser.js`). The browser is given the libraries of the `BROWSER_LIBRARIES_ENVIRONMENT`, if conda has it.
function browser_gestures(page_paths::AbstractVector{<:AbstractString})::Vector{Dict{String, Any}}
    plotly_path = SomeGraphs.Common.plotly_js_path()
    command = node_command(`$(joinpath(@__DIR__, "browser.js")) $(playwright_directory()) $(plotly_path) $(page_paths)`)
    libraries = browser_libraries_directory()
    if libraries !== nothing
        command = addenv(command, "LD_LIBRARY_PATH" => libraries)
    end
    results = [JSON.parse(line) for line in split(read(command, String), "\n") if !isempty(line)]
    if length(results) == 1 && haskey(results[1], "launch_error")
        error(  # UNTESTED
            "can't launch the browser: $(results[1]["launch_error"])\n" *
            "if it lacks libraries (e.g. libatk-bridge-2.0, libgbm), the conda environment " *
            "$(BROWSER_LIBRARIES_ENVIRONMENT) may provide them",
        )
    end
    return results
end

# What failed in the `results` of gestures (see `browser_gestures`), each prefixed by its page and gesture: a gesture
# must take effect (a reset must bring back the ranges of the loaded page), hold, not loop, and raise no page error.
function browser_failures(results::AbstractVector{<:AbstractDict})::Vector{String}
    failures = String[]
    for result in results
        context = "$(result["page"]): $(result["gesture"])"
        if !isempty(result["errors"])
            push!(failures, "$(context): page errors: $(join(result["errors"], "; "))")  # UNTESTED
        end
        if !result["held"]
            push!(failures, "$(context): didn't hold")  # UNTESTED
        end
        if result["renders"] > MAX_GESTURE_RENDERS
            push!(failures, "$(context): $(result["renders"]) renders")  # UNTESTED
        end
        if result["is_reset"] && !result["did_reset"]
            push!(failures, "$(context): didn't reset")  # UNTESTED
        end
        if !result["took_effect"]
            push!(failures, "$(context): took no effect")  # UNTESTED
        end
    end
    return failures
end
