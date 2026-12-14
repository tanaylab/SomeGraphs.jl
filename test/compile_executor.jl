# Run the compile test's cases (the workload's `WORKLOAD_CASES`, then the canary) in a fresh process, as
# `julia --project=<package> --trace-compile=<trace> test/compile_executor.jl <trace>`. Each graph is built when its
# first case runs, as the case `<graph>.build`. When anything compiles during a case (the `trace` grows), this prints
# `RAISED <case>`, then the new lines of the trace. It first prints `CACHE <path>`, the compiled cache of the package it
# loaded.

using SomeGraphs

import SomeGraphs.Common.stop_kaleido
import SomeGraphs.Workloads.GRAPHS
import SomeGraphs.Workloads.WORKLOAD_CASES
import SomeGraphs.Workloads.WorkloadCase

# A vector type which only this test defines, so no workload can cover it.
struct CanaryVector <: AbstractVector{Float32}
    vector::Vector{Float32}
end

function Base.size(canary::CanaryVector)::Tuple{Int}
    return size(canary.vector)
end

function Base.getindex(canary::CanaryVector, index::Int)::Float32
    return canary.vector[index]
end

# The case which must always compile: a public function given a `CanaryVector`.
const CANARY = WorkloadCase("canary", "points", _ -> VectorValuesData(CanaryVector(Float32[1, 2, 3])))

# Apply the `call` to the `arguments`, and print what it compiled, if anything, as the case named `case_name`. This
# isn't specialized on the `call` and the `arguments`. Otherwise, everything the call reaches without a dynamic dispatch
# would compile with this function, before the trace is measured.
function report_compiles(
    @nospecialize(call::Function),
    @nospecialize(arguments::Tuple),
    trace::AbstractString,
    case_name::AbstractString,
)::Any
    size_before = filesize(trace)
    result = call(arguments...)
    size_after = filesize(trace)
    if size_after > size_before
        println("RAISED $(case_name)")
        open(trace) do file
            seek(file, size_before)
            print(read(file, String))
            return nothing
        end
    end
    return result
end

function main(trace::AbstractString)::Nothing
    # The compiled cache of the package which this process loaded, since what compiles depends on it.
    println("CACHE $(Base.pkgorigins[Base.PkgId(SomeGraphs)].cachepath)")

    # Compile `report_compiles` itself before the first case.
    report_compiles(identity, (nothing,), trace, "warmup")

    graph_per_name = Dict{String, Graph}()
    for workload_case in [WORKLOAD_CASES; CANARY]
        graph = get(graph_per_name, workload_case.graph, nothing)
        if graph === nothing
            build_name = "$(workload_case.graph).build"
            println("CASE $(build_name)")
            graph = report_compiles(GRAPHS[workload_case.graph], (), trace, build_name)
            graph_per_name[workload_case.graph] = graph
        end
        println("CASE $(workload_case.name)")
        report_compiles(workload_case.call, (graph,), trace, workload_case.name)
    end

    stop_kaleido()
    return nothing
end

main(ARGS[1])
