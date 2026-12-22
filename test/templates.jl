# The purpose of each name of a purpose in the template filler's fixture, which is the name of the purpose.
const TEMPLATE_PURPOSES = Dict(string(purpose) => purpose for purpose in instances(TemplatePurpose))

# The parameters of a template in the template filler's fixture, with their lists of names and their parts.
function template_parameters(parameters::AbstractDict)::Dict{String, Any}
    return Dict{String, Any}(name => template_value(value) for (name, value) in parameters)
end

# The value of a parameter in the template filler's fixture.
function template_value(value::Any)::Any
    if value isa AbstractVector
        return TemplatePart[template_value(part) for part in value]
    elseif value isa AbstractDict && haskey(value, "names")
        return TemplateNames(; names = Vector{String}(value["names"]), counted = value["counted"])
    elseif value isa AbstractDict
        templates = Dict(TEMPLATE_PURPOSES[name] => template for (name, template) in value["templates"])
        return TemplatePart(; templates, parameters = template_parameters(value["parameters"]))
    else
        return value
    end
end

# The exception of each kind of error in the template filler's fixture. A caller's mistake is `invalid`.
const ERROR_EXCEPTIONS = Dict("invalid" => ArgumentError)

# The fixture of SomeGraphs.js's template filler: each case fills a template, and gives the exact text or the kind of
# its error.
nested_test("templates") do
    fixtures_directory = joinpath(@__DIR__, "fixtures", "template_filler")
    for file_name in readdir(fixtures_directory)
        nested_test(chop(file_name; tail = length(".json"))) do
            fixture = JSON.parse(read(joinpath(fixtures_directory, file_name), String))
            inputs = fixture["inputs"]
            template = inputs["template"]
            parameters = template_parameters(inputs["parameters"])
            purpose = TEMPLATE_PURPOSES[inputs["purpose"]]
            axis = inputs["axis"]
            if haskey(fixture, "error")
                @test_throws ERROR_EXCEPTIONS[fixture["error"]] fill_template(template; parameters, purpose, axis)
            else
                @test fill_template(template; parameters, purpose, axis) == fixture["expected"]
            end
            return nothing
        end
    end

    # The forms of numbers which the fixtures do not have.
    nested_test("javascript_numbers") do
        parameters = Dict("zero" => 0, "negative" => -2.5, "small" => 0.000001, "tiny" => 1.5e-7)
        @test fill_template("{zero} {negative} {small} {tiny}"; parameters, purpose = TitlePurpose) ==
              "0 -2.5 0.000001 1.5e-7"
        return nothing
    end

    # The values which the fixtures can't have: a number which isn't finite, and a value of another type.
    nested_test("wrong_values") do
        @test_throws ArgumentError fill_template("{value}"; parameters = Dict("value" => Inf), purpose = TitlePurpose)
        @test_throws ArgumentError fill_template(
            "{value}";
            parameters = Dict("value" => :value),
            purpose = TitlePurpose,
        )
        return nothing
    end

    return nothing
end
