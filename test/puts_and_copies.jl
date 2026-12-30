# The function of each name of a function in the puts' and copies' fixture, and the names of its positional arguments
# after its sinks. Its other arguments are keywords.
const FIXTURE_FUNCTIONS = Dict{String, Tuple{Function, Vector{String}}}(
    "put_vector_data" => (put_vector_data!, ["value_per_entry"]),
    "put_vector_names_data" => (put_vector_names_data!, ["name_per_entry"]),
    "put_vector_mask_data" => (put_vector_mask_data!, ["is_shown_per_entry"]),
    "put_vector_order_data" => (put_vector_order_data!, ["order"]),
    "put_vector_tree_data" => (put_vector_tree_data!, ["hclust"]),
    "put_matrix_data" => (put_matrix_data!, ["value_per_row_per_column"]),
    "put_matrix_names_data" => (put_matrix_names_data!, String[]),
    "put_entities_data" => (put_entities_data!, ["source"]),
    "put_arrangement_data" => (put_arrangement_data!, ["source"]),
    "put_placement" => (put_placement!, ["placement"]),
    "add_hovers" => (add_hovers!, ["hovers"]),
    "get_vector_names_data" => (get_vector_names_data, String[]),
    "get_matrix_names_data" => (get_matrix_names_data, String[]),
)

# The copies, which take only keywords, with their sinks as the `destination`.
const FIXTURE_COPIES = Dict{String, Function}(
    "copy_entities" => copy_entities!,
    "copy_arrangement" => copy_arrangement!,
    "copy_annotations" => copy_annotations!,
    "copy_configuration" => copy_configuration!,
    "copy_side" => copy_side!,
)

# The parts which a visit visits but the fixture doesn't list: the views and the sides of a heatmap, which aren't
# structs of the graph. A graph is listed by its kind.
const FIXTURE_UNLISTED_PARTS = Union{
    SomeGraphsSchema.AbstractFields,
    SomeGraphsSchema.AbstractConfigurationFields,
    SomeGraphsSchema.VectorDataFields,
    SomeGraphsSchema.MatrixDataFields,
    SomeGraphsSchema.PartFields,
    SomeGraphsSchema.HeatmapSide,
}

# The value of SomeGraphs.jl of an argument of a case of the fixture. A copy's `source` is a sink of the `source_graph`.
function fixture_argument(name::AbstractString, json::Any, function_name::AbstractString, source_graph::Any)::Any
    if json === nothing
        return nothing
    elseif name == "source" && startswith(function_name, "copy_")
        return fixture_sinks(source_graph, json)
    elseif name == "source"
        return fixture_object(json, function_name == "put_entities_data" ? "VectorEntitiesData" : "ArrangementData")
    elseif name == "placement"
        return fixture_object(json, "SidePlacement")
    elseif name == "hclust"
        return fixture_object(Dict("order" => json["order"], "hclust" => json), "SidePlacement").hclust
    elseif name == "order"
        entities = Dict("names" => nothing, "hover_lines" => [], "mask" => nothing, "order" => json)
        return fixture_object(entities, "VectorEntitiesData").order
    elseif json isa AbstractDict
        return fixture_object(json)
    elseif json isa AbstractVector
        return fixture_array(json)
    else
        return json
    end
end

# Call the function of a case of the fixture on its `sinks` with its `arguments`, and return its result.
function call_fixture_function(
    function_name::AbstractString,
    sinks::Any,
    arguments::AbstractDict,
    source_graph::Any,
)::Any
    values = Dict(name => fixture_argument(name, value, function_name, source_graph) for (name, value) in arguments)
    if haskey(FIXTURE_COPIES, function_name)
        keywords = (Symbol(name) => value for (name, value) in values)
        return FIXTURE_COPIES[function_name](; destination = sinks, keywords...)
    end
    called_function, positional_names = FIXTURE_FUNCTIONS[function_name]
    keywords = (Symbol(name) => value for (name, value) in values if !(name in positional_names))
    return called_function(sinks, (values[name] for name in positional_names)...; keywords...)
end

# Apply the `clone_changes` of a clone case to the `clone`: set a field, and an entry of an array (at a 0-based index),
# each at its path of field names.
function apply_clone_changes(clone::SomeGraphsSchema.Graph, changes::AbstractDict)::Nothing
    field = changes["field"]
    owner = foldl(getproperty, Symbol.(field["path"][1:(end - 1)]); init = clone)
    setproperty!(owner, Symbol(field["path"][end]), field["value"])
    entry = changes["entry"]
    array = foldl(getproperty, Symbol.(entry["path"]); init = clone)
    array[entry["index"] + 1] = entry["value"]
    return nothing
end

# The fixture of SomeGraphs.js's puts and copies: each case calls a put, a get, a copy, `add_hovers`, the visit of the
# parts or the clone on a graph, and gives the graph after it, the result of the get, the kinds the visit visits, or the
# kind of its error.
nested_test("puts_and_copies") do
    fixtures_directory = joinpath(@__DIR__, "fixtures", "puts_and_copies")
    for file_name in readdir(fixtures_directory)
        nested_test(chop(file_name; tail = length(".json"))) do
            fixture = JSON.parse(read(joinpath(fixtures_directory, file_name), String))
            inputs = fixture["inputs"]
            function_name = inputs["function"]
            graph = fixture_object(inputs["graph"])
            source_graph = haskey(inputs, "source_graph") ? fixture_object(inputs["source_graph"]) : graph
            if haskey(fixture, "error")
                @test fixture["error"] == "invalid"
                @test_throws Union{ArgumentError, MethodError, TypeError} call_fixture_function(
                    function_name,
                    fixture_sinks(graph, inputs["sinks"]),
                    inputs["arguments"],
                    source_graph,
                )
                return nothing
            end
            expected = fixture["expected"]
            if function_name == "visit_graph_parts"
                kinds = String[]
                target = isempty(inputs["sinks"]) ? graph : fixture_sinks(graph, inputs["sinks"])
                visit_graph_parts(target) do part
                    if part isa SomeGraphsSchema.Graph
                        push!(kinds, chop(String(nameof(typeof(part.data))); tail = length("Data")))
                    elseif !(part isa FIXTURE_UNLISTED_PARTS)
                        push!(kinds, String(nameof(typeof(part))))
                    end
                    return nothing
                end
                @test sort!(kinds) == expected["kinds"]
                return nothing
            elseif function_name == "clone_sharing_data"
                clone = clone_graph_sharing_data(graph)
                apply_clone_changes(clone, inputs["clone_changes"])
                @test is_same_fixture_value(clone.data, fixture_object(expected["clone"]["data"]))
                @test is_same_fixture_value(clone.configuration, fixture_object(expected["clone"]["configuration"]))
            else
                result = call_fixture_function(
                    function_name,
                    fixture_sinks(graph, inputs["sinks"]),
                    inputs["arguments"],
                    source_graph,
                )
                if function_name == "get_vector_names_data"
                    @test is_same_fixture_value(result, fixture_argument("names", expected["names"], "", nothing))
                    return nothing
                elseif function_name == "get_matrix_names_data"
                    for name in ("name_per_row", "name_per_column")
                        @test is_same_fixture_value(
                            getproperty(result, Symbol(name)),
                            fixture_argument(name, expected[name], "", nothing),
                        )
                    end
                    return nothing
                end
                @test result === nothing
            end
            @test is_same_fixture_value(graph.data, fixture_object(expected["data"]))
            if haskey(expected, "configuration")
                @test is_same_fixture_value(graph.configuration, fixture_object(expected["configuration"]))
            end
            return nothing
        end
    end
    return nothing
end
