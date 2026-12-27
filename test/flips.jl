# A graph of the flips' fixture, from its wire form, with its arrays inline.
function fixture_graph(json::AbstractDict)::SomeGraphsSchema.Graph
    graph_type = getfield(SomeGraphsSchema, Symbol(json["kind"]))
    message = JSON.json(Dict("version" => SomeGraphsSchema.SCHEMA_VERSION, "buffers" => [], "value" => json))
    return SomeGraphsSchema.from_wire(graph_type, message; name = "graph")
end

# Whether two values of the schema are the same, whatever the layouts of their matrices. A flipped matrix is a
# transposed view, which goes on the wire in another layout than the expected one.
function is_same_value(left::Any, right::Any)::Bool
    if left isa AbstractArray
        return right isa AbstractArray &&
               size(left) == size(right) &&
               all(is_same_value(left_entry, right_entry) for (left_entry, right_entry) in zip(left, right))
    elseif left isa Union{Number, AbstractString, Symbol, Enum, Nothing} || fieldcount(typeof(left)) == 0
        return typeof(left) == typeof(right) && isequal(left, right)
    else
        return typeof(left) == typeof(right) &&
               all(is_same_value(getfield(left, name), getfield(right, name)) for name in fieldnames(typeof(left)))
    end
end

# The fixture of SomeGraphs.js's flips: each case flips the axes of a graph, and gives the flipped graph, or the kind of
# its error for a graph which has no axes to flip.
nested_test("flips") do
    fixtures_directory = joinpath(@__DIR__, "fixtures", "flips")
    for file_name in readdir(fixtures_directory)
        nested_test(chop(file_name; tail = length(".json"))) do
            fixture = JSON.parse(read(joinpath(fixtures_directory, file_name), String))
            graph = fixture_graph(fixture["inputs"]["graph"])
            if haskey(fixture, "error")
                @test fixture["error"] == "invalid"
                @test_throws Union{ArgumentError, MethodError, TypeError} flip_graph_axes(graph)
                @test_throws Union{ArgumentError, MethodError, TypeError} flip_graph_axes!(graph)
            else
                original = fixture_graph(fixture["inputs"]["graph"])
                expected = fixture_graph(fixture["expected"]["graph"])
                @test is_same_value(flip_graph_axes(graph), expected)
                @test is_same_value(graph, original)
                @test flip_graph_axes!(graph) === graph
                @test is_same_value(graph, expected)
                @test !is_same_value(graph, original)
            end
            return nothing
        end
    end
    return nothing
end
