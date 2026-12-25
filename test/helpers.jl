# The function of each name of a function in the helpers' fixture.
const HELPER_FUNCTIONS = Dict{String, Function}(
    "number_text" => number_text,
    "percent_text" => percent_text,
    "scientific_text" => scientific_text,
    "number_format" => number_format,
    "percent_format" => percent_format,
    "scientific_format" => scientific_format,
    "log_hover_format" => log_hover_format,
    "data_size" => heatmap_data_size,
    "cell_size" => heatmap_cell_size,
    "is_relevant_field" => is_relevant_field,
    "is_specified_field" => is_specified_field,
)

# The cases of the helpers' fixture whose values SomeGraphs.jl doesn't have: the computed palettes, and the constants
# which differ from the generated ones.
const SKIPPED_HELPER_CASES = ("categorical_palette.", "constant.default_hover_format.", "constant.named_color_scales.")

# The refused cases of the helpers' fixture whose arguments the types of the keywords refuse (with a `TypeError`). A
# helper refuses any other invalid case with an `ArgumentError`.
const TYPE_ERROR_CASES = ("number_text.fractional_digits.json",)

# The numbers which aren't finite, as the helpers' fixture writes them.
const SPECIAL_NUMBERS = Dict("NaN" => NaN, "Inf" => Inf, "-Inf" => -Inf)

# The value of SomeGraphs.jl of the object of a case of the helpers' fixture: a number, or the wire form of a value of
# the schema. A graph is in the form of the puts' and copies' fixture, so a graph without a configuration has the
# default one.
function helper_object(object::Any)::Any
    if object isa AbstractString
        return SPECIAL_NUMBERS[object]
    elseif object isa AbstractDict
        if endswith(object["kind"], "Graph") && !haskey(object, "configuration")
            configuration_type = getfield(SomeGraphsSchema, Symbol(object["kind"] * "Configuration"))
            configuration_text, _ = SomeGraphsSchema.to_wire(configuration_type())
            object = Dict{String, Any}(object)
            object["configuration"] = JSON.parse(configuration_text)["value"]
        end
        message = JSON.json(Dict("version" => SomeGraphsSchema.SCHEMA_VERSION, "buffers" => [], "value" => object))
        schema_type = getfield(SomeGraphsSchema, Symbol(object["kind"]))
        return SchemaConverter.some_graphs_value(SomeGraphsSchema.from_wire(schema_type, message))
    else
        return object
    end
end

# The value of SomeGraphs.jl of a keyword argument of a case of the helpers' fixture.
function helper_argument(name::AbstractString, value::Any)::Any
    if name == "cell_size"
        return GenericSize{Maybe{Float32}}(; width = value["width"], height = value["height"])
    elseif name == "data_size"
        return PixelSize(; width = value["width"], height = value["height"])
    elseif name == "log_base" && value !== nothing
        return getfield(SomeGraphs, Symbol(value))
    else
        return value
    end
end

# The wire form of a result of a helper, as the helpers' fixture writes it.
function helper_result(result::Any)::Any
    if result isa HoverFormat
        text, _ = SomeGraphsSchema.to_wire(SchemaConverter.schema_value(result))
        return JSON.parse(text)["value"]
    elseif result isa GenericSize
        return Dict("width" => result.width, "height" => result.height)
    else
        return result
    end
end

# The fixture of SomeGraphs.js's helpers: each case calls a helper, and gives its exact result or the kind of its error,
# or gives the value of a constant.
nested_test("helpers") do
    fixtures_directory = joinpath(@__DIR__, "fixtures", "helpers")
    for file_name in readdir(fixtures_directory)
        if any(startswith(file_name, prefix) for prefix in SKIPPED_HELPER_CASES)
            continue
        end
        nested_test(chop(file_name; tail = length(".json"))) do
            fixture = JSON.parse(read(joinpath(fixtures_directory, file_name), String))
            inputs = fixture["inputs"]
            if haskey(inputs, "constant")
                @test getfield(SomeGraphs, Symbol(inputs["constant"])) == fixture["expected"]
                return nothing
            end
            helper = HELPER_FUNCTIONS[inputs["function"]]
            arguments = (Symbol(name) => helper_argument(name, value) for (name, value) in inputs["arguments"])
            object = get(inputs, "object", nothing)
            call = if object === nothing
                () -> helper(; arguments...)
            else
                () -> helper(helper_object(object); arguments...)
            end
            if haskey(fixture, "error")
                @test fixture["error"] == "invalid"
                @test_throws (file_name in TYPE_ERROR_CASES ? TypeError : ArgumentError) call()
            else
                @test helper_result(call()) == fixture["expected"]
            end
            return nothing
        end
    end
    return nothing
end
