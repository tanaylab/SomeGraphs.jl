# Check every scripted SomeGraphs page in a directory in a headless Chromium (see `browser.js` and `browser_failures`).
# Usage: `julia --project=test test/browser_matrix.jl <directory>` (`make browser_matrix` writes all the test pages
# there first). The pages are split between `BROWSER_MATRIX_PROCESSES` browsers. Every result goes to
# `<directory>/browser_matrix.jsonl`, each failure is printed, and any failure makes the exit status 1.

using NodeJS_22_jll
using SomeGraphs

import SomeGraphs.Common.JSON
import SomeGraphs.Common.Maybe

include("browser_tools.jl")

# How many browsers check the pages at once.
const BROWSER_MATRIX_PROCESSES = 8

# Whether the page at a `path` runs SomeGraphs' browser script (a page includes it only if its graph needs it).
function is_scripted_page(path::AbstractString)::Bool
    return occursin("some_graphs_attach(", read(path, String))
end

# Check the pages of the `directory`.
function check_pages(directory::AbstractString)::Nothing
    paths = [joinpath(directory, name) for name in readdir(directory) if endswith(name, ".html")]
    filter!(is_scripted_page, paths)
    n_chunks = min(BROWSER_MATRIX_PROCESSES, length(paths))
    chunks = [paths[index:n_chunks:end] for index in 1:n_chunks]
    playwright_directory()
    results = reduce(vcat, asyncmap(browser_gestures, chunks); init = Dict{String, Any}[])
    open(joinpath(directory, "browser_matrix.jsonl"), "w") do file
        for result in results
            println(file, JSON.json(result))
        end
        return nothing
    end
    failures = browser_failures(results)
    for failure in failures
        println(failure)
    end
    println("$(length(paths)) pages, $(length(results)) gestures, $(length(failures)) failures")
    if !isempty(failures)
        exit(1)
    end
    return nothing
end

check_pages(ARGS[1])
