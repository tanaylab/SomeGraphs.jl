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

# The view function of each view of a list of parts, which takes the (1-based) `index` of the part.
const FIXTURE_PART_VIEWS = Dict{String, Function}(
    "lines" => line_part_fields,
    "series" => series_part_fields,
    "distributions" => distribution_part_fields,
)

# The suffixes of the names of the view functions of a graph, after the name of the view, by the kinds of views: the
# vector views, the vector data views, the matrix view, the entities views, and the views whose function is named as
# they are (the arrangements and the sides).
const FIXTURE_VIEW_SUFFIXES = ("_vector_fields", "_vector_data_fields", "_matrix_fields", "_entities", "")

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

# A value of the schema from its wire form with its arrays inline, whose type is its `kind`, or else the `type_name`
# (of a struct which has no `kind` on the wire).
function fixture_value(type_name::AbstractString, json::AbstractDict)::Any
    message = JSON.json(Dict("version" => SomeGraphsSchema.SCHEMA_VERSION, "buffers" => [], "value" => json))
    return SomeGraphsSchema.from_wire(getfield(SomeGraphsSchema, Symbol(get(json, "kind", type_name))), message)
end

# A vector of the fixture, with the element type of its elements: strings, Booleans, or numbers (which are exact in a
# `Float32`).
function fixture_vector(json::AbstractVector)::AbstractVector
    if all(element -> element isa AbstractString, json)
        return String[element for element in json]
    elseif all(element -> element isa Bool, json)
        return Bool[element for element in json]
    elseif all(element -> element isa Real, json)
        return Float32[element for element in json]
    else
        return Any[element for element in json]  # UNTESTED
    end
end

# A vector of the fixture, or a matrix given as the vector of its rows.
function fixture_array(json::AbstractVector)::AbstractArray
    if !isempty(json) && all(element -> element isa AbstractVector, json)
        return permutedims(reduce(hcat, [fixture_vector(row) for row in json]))
    else
        return fixture_vector(json)
    end
end

# The view named `name` of the `graph`, of the part or the annotation at the 0-based `index` (if any).
function fixture_view(graph::SomeGraphsSchema.Graph, name::AbstractString, index::Maybe{Integer})::Any
    if haskey(FIXTURE_PART_VIEWS, name)
        return FIXTURE_PART_VIEWS[name](graph; index = index + 1)
    elseif index !== nothing
        return getfield(SomeGraphsSchema, Symbol(name * "_colors_vector_fields"))(graph; index = index + 1)
    end
    for suffix in FIXTURE_VIEW_SUFFIXES
        symbol = Symbol(name * suffix)
        if isdefined(SomeGraphsSchema, symbol) && applicable(getfield(SomeGraphsSchema, symbol), graph)
            return getfield(SomeGraphsSchema, symbol)(graph)
        end
    end
    return error("no view $(name) of a $(nameof(typeof(graph)))")  # UNTESTED
end

# The sink of the `graph` which the fixture gives as `{view, index, role, half, leaf}`, or the collection of an array of
# them.
function fixture_sinks(graph::SomeGraphsSchema.Graph, json::Any)::Any
    if json isa AbstractVector
        return Any[fixture_sinks(graph, element) for element in json]
    end
    sink = fixture_view(graph, json["view"], get(json, "index", nothing))
    if haskey(json, "role")
        sink = getproperty(sink, Symbol(json["role"]))
    end
    if haskey(json, "half")
        sink = getfield(sink, Symbol(json["half"]))
    end
    if haskey(json, "leaf")
        if sink isa SomeGraphsSchema.AbstractFields
            sink = getfield(sink, :data)
        end
        sink = getproperty(sink, Symbol(json["leaf"]))
    end
    return sink
end

# The value of SomeGraphs.jl of an argument of a case of the fixture. A copy's `source` is a sink of the `source_graph`.
function fixture_argument(name::AbstractString, json::Any, function_name::AbstractString, source_graph::Any)::Any
    if json === nothing
        return nothing
    elseif name == "source" && startswith(function_name, "copy_")
        return fixture_sinks(source_graph, json)
    elseif name == "source"
        return fixture_value(function_name == "put_entities_data" ? "VectorEntitiesData" : "ArrangementData", json)
    elseif name == "placement"
        return fixture_value("SidePlacement", json)
    elseif name == "hclust"
        return fixture_value("SidePlacement", Dict("order" => json["order"], "hclust" => json)).hclust
    elseif name == "order"
        entities = Dict("names" => nothing, "hover_lines" => [], "mask" => nothing, "order" => json)
        return fixture_value("VectorEntitiesData", entities).order
    elseif json isa AbstractDict
        return fixture_value("", json)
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

# Whether a value of SomeGraphs.jl is the same as a value of the fixture, whatever the element types of their arrays.
function is_same_fixture_value(left::Any, right::Any)::Bool
    if left isa AbstractArray
        return right isa AbstractArray &&
               size(left) == size(right) &&
               all(is_same_fixture_value(left_entry, right_entry) for (left_entry, right_entry) in zip(left, right))
    elseif left isa Bool || right isa Bool
        return left isa Bool && right isa Bool && left == right
    elseif left isa Real
        return right isa Real && isequal(left, right)
    elseif left isa Union{AbstractString, Symbol, Enum, Nothing} || fieldcount(typeof(left)) == 0
        return typeof(left) == typeof(right) && isequal(left, right)
    else
        return nameof(typeof(left)) == nameof(typeof(right)) && all(
            is_same_fixture_value(getfield(left, name), getfield(right, name)) for name in fieldnames(typeof(left))
        )
    end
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
            graph = helper_object(inputs["graph"])
            source_graph = haskey(inputs, "source_graph") ? helper_object(inputs["source_graph"]) : graph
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
                @test is_same_fixture_value(clone.data, fixture_value("", expected["clone"]["data"]))
                @test is_same_fixture_value(clone.configuration, fixture_value("", expected["clone"]["configuration"]))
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
            @test is_same_fixture_value(graph.data, fixture_value("", expected["data"]))
            if haskey(expected, "configuration")
                @test is_same_fixture_value(graph.configuration, fixture_value("", expected["configuration"]))
            end
            return nothing
        end
    end
    return nothing
end
