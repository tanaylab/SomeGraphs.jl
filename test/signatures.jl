# The public names of SomeGraphs.jl which the signatures' fixture doesn't cover: the layer 2 functions, whose entries
# come with A7.118 of MCL_JS_TS_PLAN.md.
const LAYER_2_NAMES = Set([:matrix_sink_error, :vector_sink_error])

# The modules whose exports are SomeGraphs.jl's public names. The export driver stays in its own module.
const PUBLIC_MODULES = [SomeGraphs, SomeGraphs.ExportDriver]

# A parameter of a signature: its `name`, its `form` (`positional` or `keyword`), and its `default` (`<required>`,
# `<computed>`, or the JSON text of a literal).
struct SignatureParameter
    name::String
    form::String
    default::String
end

# Whether a binding of SomeGraphs.jl is written by hand: a function or a type defined in the package, outside the
# generated `SomeGraphsSchema`. A constant, and a name of another package's type, are neither.
function is_hand_written_binding(value::Any)::Bool
    if value isa Function || value isa Type
        definition_module = value isa Function ? parentmodule(value) : parentmodule(Base.unwrap_unionall(value))
        return is_package_module(definition_module) && definition_module !== SomeGraphsSchema
    else
        return false
    end
end

# Whether a `module_` is SomeGraphs or one of its submodules.
function is_package_module(module_::Module)::Bool
    while true
        if module_ === SomeGraphs
            return true
        end
        parent = parentmodule(module_)
        if parent === module_
            return false
        end
        module_ = parent
    end
end

# The hand-written public names of SomeGraphs.jl, but the layer 2 ones.
function hand_written_public_names()::Set{Symbol}
    generated_names = Set(names(SomeGraphsSchema))
    public_names = Set{Symbol}()
    for public_module in PUBLIC_MODULES
        for name in names(public_module)
            if !(name in generated_names) &&
               !(name in LAYER_2_NAMES) &&
               is_hand_written_binding(getfield(public_module, name))
                push!(public_names, name)
            end
        end
    end
    return public_names
end

# The binding of a public `name` of SomeGraphs.jl (hand-written or generated), or `nothing` if it has none.
function public_binding(name::Symbol)::Any
    for public_module in PUBLIC_MODULES
        if name in names(public_module)
            return getfield(public_module, name)
        end
    end
    return nothing
end

# The expression which defines a `method`, parsed from its source file, from its line on.
function method_definition(method::Method)::Any
    lines = readlines(String(method.file))
    text = join(lines[(method.line):end], "\n")
    definition, _ = Meta.parse(text, 1; greedy = true)
    return definition
end

# The expression without the macro calls around it (e.g. `Base.@nospecializeinfer` and `@kwdef`).
function without_macros(expression::Any)::Any
    while expression isa Expr && expression.head == :macrocall
        expression = expression.args[end]
    end
    return expression
end

# The call of the signature of a function's definition, without its return type and its `where` clause.
function definition_call(definition::Expr)::Expr
    signature = definition.args[1]
    while signature.head == :where || signature.head == :(::)
        signature = signature.args[1]
    end
    @assert signature.head == :call
    return signature
end

# The name of a parameter in a signature, without its type, its default and its `@nospecialize`.
function parameter_name(parameter::Any)::String
    parameter = without_macros(parameter)
    if parameter isa Symbol
        return String(parameter)
    else
        @assert parameter.head == :kw || parameter.head == :(=) || parameter.head == :(::)
        return parameter_name(parameter.args[1])
    end
end

# The default of a parameter, as the fixture writes it: `<required>` if it has none, the JSON text of a literal (or of a
# constant which holds one), and `<computed>` otherwise.
function parameter_default(parameter::Any, module_::Module)::String
    parameter = without_macros(parameter)
    if !(parameter isa Expr && (parameter.head == :kw || parameter.head == :(=)))
        return "<required>"
    end
    default = parameter.args[2]
    if default isa Symbol && default != :nothing && isdefined(module_, default) && isconst(module_, default)
        default = getfield(module_, default)
    end
    if default === :nothing || default === nothing
        return "null"
    elseif default isa Union{Bool, Real, AbstractString}
        return JSON.json(default)
    else
        return "<computed>"
    end
end

# The parameters of the call of a definition, in the `module_` it is in.
function call_parameters(call::Expr, module_::Module)::Vector{SignatureParameter}
    parameters = SignatureParameter[]
    arguments = call.args[2:end]
    if !isempty(arguments) && arguments[1] isa Expr && arguments[1].head == :parameters
        keywords = arguments[1].args
        arguments = arguments[2:end]
    else
        keywords = Any[]
    end
    for argument in arguments
        push!(
            parameters,
            SignatureParameter(parameter_name(argument), "positional", parameter_default(argument, module_)),
        )
    end
    for keyword in keywords
        push!(parameters, SignatureParameter(parameter_name(keyword), "keyword", parameter_default(keyword, module_)))
    end
    return parameters
end

# The parameters of a definition: of its function, or the keywords of the fields of a struct (as `@kwdef` makes them).
function definition_parameters(definition::Any, module_::Module)::Vector{SignatureParameter}
    definition = without_macros(definition)
    if definition.head == :struct
        parameters = SignatureParameter[]
        for field in definition.args[3].args
            if field isa Symbol || (field isa Expr && field.head in (:(::), :(=)))
                push!(
                    parameters,
                    SignatureParameter(parameter_name(field), "keyword", parameter_default(field, module_)),
                )
            end
        end
        return parameters
    else
        return call_parameters(definition_call(definition), module_)
    end
end

# The parameters of a `method`, from its source.
function method_parameters(method::Method)::Vector{SignatureParameter}
    return definition_parameters(method_definition(method), method.module)
end

# The methods which define a function or a constructor of a `binding`, one per definition in the source. A method with
# positional defaults is several methods of one definition. A constructor whose entry has keywords is the method which
# a keyword call dispatches to.
function binding_methods(binding::Any, has_keywords::Bool)::Vector{Method}
    if binding isa Type && has_keywords
        return Method[which(Core.kwcall, Tuple{NamedTuple, Type{binding}})]
    end
    methods_per_location = Dict{Tuple{Symbol, Int32}, Method}()
    for method in methods(binding)
        if is_package_module(method.module) && !(binding isa Type && !isempty(Base.kwarg_decl(method)))
            location = (method.file, method.line)
            current = get(methods_per_location, location, nothing)
            if current === nothing || method.nargs > current.nargs
                methods_per_location[location] = method
            end
        end
    end
    return collect(values(methods_per_location))
end

# The public parameters of a signature: those whose name doesn't start with `_`. A method's first positional parameter
# is its object, which isn't one of its parameters.
function public_parameters(parameters::Vector{SignatureParameter}, kind::AbstractString)::Vector{SignatureParameter}
    if kind == "method"
        @assert !isempty(parameters) && parameters[1].form == "positional"
        parameters = parameters[2:end]
    end
    return [parameter for parameter in parameters if !startswith(parameter.name, "_")]
end

# The parameters which an entry of the fixture expects of Julia: its approved difference for Julia, if any, or else its
# parameters.
function expected_parameters(expected::AbstractDict)::Vector{SignatureParameter}
    julia_differences = [
        difference["parameters"] for
        difference in expected["approved_differences"] if "julia" in difference["languages"]
    ]
    parameters = isempty(julia_differences) ? expected["parameters"] : julia_differences[end]
    return [SignatureParameter(parameter["name"], parameter["form"], parameter["default"]) for parameter in parameters]
end

# The parameters in the order the fixture compares them: the positional ones in their order, and the keywords by their
# names.
function compared_parameters(parameters::Vector{SignatureParameter})::Vector{SignatureParameter}
    positional = [parameter for parameter in parameters if parameter.form == "positional"]
    keywords =
        sort([parameter for parameter in parameters if parameter.form == "keyword"]; by = parameter -> parameter.name)
    return vcat(positional, keywords)
end

# The fixture of SomeGraphs.js's signatures: each case gives the signature of an operation of the one API which some
# language writes by hand. Each of SomeGraphs.jl's hand-written public functions and constructors is an entry of
# Julia's, and has its signature.
nested_test("signatures") do
    fixtures_directory = joinpath(@__DIR__, "fixtures", "signatures")
    listed_names = Set{Symbol}()
    for file_name in readdir(fixtures_directory)
        fixture = JSON.parse(read(joinpath(fixtures_directory, file_name), String))
        operation = fixture["inputs"]["operation"]
        expected = fixture["expected"]
        name = Symbol(operation)
        push!(listed_names, name)
        nested_test(chop(file_name; tail = length(".json"))) do
            binding = public_binding(name)
            if get(expected, "undecided", nothing) !== nothing
                @warn "the signature of $(operation) is undecided: $(expected["undecided"])"
            end
            for pending in something(get(expected, "pending", nothing), [])
                if "julia" in pending["languages"]
                    @warn "the signature of $(operation) is pending: $(pending["step"])"
                end
            end
            if !("julia" in expected["languages"])
                @test binding === nothing
                return nothing
            end
            @test binding !== nothing
            if binding === nothing
                return nothing
            end
            kind = expected["kind"]
            @test (kind == "constructor") == (binding isa Type)
            if kind == "method"
                object_type = getfield(SomeGraphs, Symbol(expected["object"]))
                for method in binding_methods(binding, false)
                    @test Base.unwrap_unionall(method.sig).parameters[2] <: object_type
                end
            end
            parameters = expected_parameters(expected)
            has_keywords = any(parameter.form == "keyword" for parameter in parameters)
            binding_definitions = binding_methods(binding, has_keywords)
            @test !isempty(binding_definitions)
            for method in binding_definitions
                actual = public_parameters(method_parameters(method), kind)
                @test compared_parameters(actual) == compared_parameters(parameters)
            end
            return nothing
        end
    end

    nested_test("listed") do
        @test setdiff(hand_written_public_names(), listed_names) == Set{Symbol}()
        return nothing
    end
end
