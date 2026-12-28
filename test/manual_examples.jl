# Check that every example of the built manual draws, with no error box and no error of its page, in the headless
# Chrome of the export driver. The argument is the directory of the manual (`docs/v<version>`). Each of its pages which
# draws examples (by `SomeGraphs.show_examples`) is opened, and each problem is printed. It fails if there is one, or if
# no page draws examples.

using SomeGraphs

import SomeGraphs.ExportDriver.examples_problems

function main(manual_directory::AbstractString)::Nothing
    n_pages = 0
    n_problems = 0
    for name in sort(readdir(manual_directory))
        path = joinpath(manual_directory, name)
        if endswith(name, ".html") && occursin("SomeGraphs.show_examples()", read(path, String))
            n_pages += 1
            for problem in examples_problems(path)
                println("$(path): $(problem)")
                n_problems += 1
            end
        end
    end
    if n_pages == 0
        println("No page of $(manual_directory) draws examples.")
        exit(1)
    elseif n_problems > 0
        println("$(n_problems) problems in the examples of $(n_pages) pages.")
        exit(1)
    else
        println("The examples of $(n_pages) pages draw.")
    end
    return nothing
end

main(only(ARGS))
