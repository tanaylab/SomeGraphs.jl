# The helpers which read the cases of the fixtures that call functions on graphs: the puts' and copies' fixture here,
# and the fixtures of the packages built on SomeGraphs.jl (such as MetacellsGraphs.jl's), which include this file.

# The value of the schema of the wire form of an `object` with its arrays inline, whose type is its `kind`, or else the
# `type_name` (of a struct which has no `kind` on the wire). A graph without a configuration has the default one.
function fixture_object(object::AbstractDict, type_name::AbstractString = "")::Any
    kind = get(object, "kind", type_name)
    if endswith(kind, "Graph") && !haskey(object, "configuration")
        configuration_type = getfield(SomeGraphsSchema, Symbol(kind * "Configuration"))
        configuration_text, _ = SomeGraphsSchema.to_wire(configuration_type())
        object = Dict{String, Any}(object)
        object["configuration"] = JSON.parse(configuration_text)["value"]
    end
    message = JSON.json(Dict("version" => SomeGraphsSchema.SCHEMA_VERSION, "buffers" => [], "value" => object))
    return SomeGraphsSchema.from_wire(getfield(SomeGraphsSchema, Symbol(kind)), message)
end

# A vector of a fixture, with the element type of its elements: strings, Booleans, or numbers (which are exact in a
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

# A vector of a fixture, or a matrix given as the vector of its rows.
function fixture_array(json::AbstractVector)::AbstractArray
    if !isempty(json) && all(element -> element isa AbstractVector, json)
        return permutedims(reduce(hcat, [fixture_vector(row) for row in json]))
    else
        return fixture_vector(json)
    end
end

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

# The sink of the `graph` which a fixture gives as `{view, index, role, half, leaf}`, or the collection of an array of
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

# Whether a value of SomeGraphs.jl is the same as a value of a fixture, whatever the element types of their arrays.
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
