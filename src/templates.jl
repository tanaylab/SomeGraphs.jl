"""
Fill the templates of file names and titles.

A file name or a title of a graph is a template over the graph's parameters, such as `{x_gene}_vs_{y_gene}`.
[`fill_template`](@ref) fills it for a [`TemplatePurpose`](@ref). Every language fills templates the same way. The
rules:

  - `{name}` puts in the value of the parameter `name`. Other text stays as it is.

  - A value is a string, a number, a [`TemplateNames`](@ref), a [`TemplatePart`](@ref), or a vector of parts. A number
    is written in its shortest form which reads back the same, as JavaScript's `String` writes it: `100`, `1.5`,
    `1e+21`.

  - A list of names is named if it has up to 2, and counted otherwise. A file name gets `of_A_B` or `of_3_types`, a
    title `A, B` or `3 types`, and a description `of types A, B` or `of 3 types`. Plain `{name}` takes the form of the
    purpose. `{name:file_name}`, `{name:title}` or `{name:description}` takes the named form.

  - A part, such as a gene selection or an entry filter, is filled by its own template of the purpose, with its own
    parameters. A vector of parts is joined by `_` in a file name, and by a space otherwise.

  - An optional section `[...]` drops out when a list inside it is empty. Sections don't nest.

  - Only a file name is made safe. Each character other than an ASCII letter, a digit, `_`, `.` or `-` becomes `_`.
    When the graph has an axis, `.<axis>s` is added first, as in `.metacells`.

A template is an error if its syntax is wrong, if it names a parameter which isn't given, or if it gives a form to a
value which isn't a list of names. So is an axis for a title or a description.
"""
module Templates

export DescriptionPurpose
export FileNamePurpose
export TemplateNames
export TemplatePart
export TemplatePurpose
export TitlePurpose
export fill_template

import ..Validations.Maybe

"""
What a filled template is for

  - `FileNamePurpose` fills the file name of a graph.

  - `TitlePurpose` fills a title of a graph.

  - `DescriptionPurpose` fills the description of a graph.
"""
@enum TemplatePurpose FileNamePurpose TitlePurpose DescriptionPurpose

"""
    @kwdef struct TemplateNames
        names::AbstractVector{<:AbstractString}
        counted::AbstractString
    end

A list of `names`, such as the types of the shown entries. Up to 2 are named, and more are counted by the word
`counted`, such as `types` in `3 types`.
"""
@kwdef struct TemplateNames
    names::AbstractVector{<:AbstractString}
    counted::AbstractString
end

"""
    @kwdef struct TemplatePart
        templates::AbstractDict{TemplatePurpose, <:AbstractString}
        parameters::AbstractDict{<:AbstractString}
    end

A part with its own `templates`, such as a gene selection or an entry filter. It has a template for each
[`TemplatePurpose`](@ref), and the values of their `parameters`.
"""
@kwdef struct TemplatePart
    templates::AbstractDict{TemplatePurpose, <:AbstractString}
    parameters::AbstractDict{<:AbstractString}
end

"""
    fill_template(
        template::AbstractString;
        parameters::AbstractDict{<:AbstractString},
        purpose::TemplatePurpose,
        axis::Maybe{AbstractString} = nothing,
    )::String

Fill a `template` with the values of its `parameters`, for a `purpose`. The `axis` of the entries of the graph is given
only for a file name. A template which can't be filled is an `ArgumentError`.

```jldoctest
using SomeGraphs

types = TemplateNames(; names = ["T1", "T2", "T3"], counted = "types")
parameters = Dict("gene" => "Foxa2", "types" => types)
println(fill_template("{gene}[ in {types}]"; parameters, purpose = TitlePurpose))
println(fill_template("{gene}[_{types}]"; parameters, purpose = FileNamePurpose, axis = "metacell"))

# output

Foxa2 in 3 types
Foxa2_of_3_types.metacells
```
"""
function fill_template(
    template::AbstractString;
    parameters::AbstractDict{<:AbstractString},
    purpose::TemplatePurpose,
    axis::Maybe{AbstractString} = nothing,
)::String
    if axis !== nothing && purpose != FileNamePurpose
        throw(ArgumentError(template_message(template, "an axis for a $(purpose_name(purpose))")))
    end
    text = filled_text(template, parameters, purpose)
    if purpose != FileNamePurpose
        return text
    else
        return replace(axis === nothing ? text : "$(text).$(axis)s", r"[^A-Za-z0-9_.-]" => "_")
    end
end

# The message of an error in a `template`.
function template_message(template::AbstractString, message::AbstractString)::String
    return "$(message) in the template: $(repr(template))"
end

# The name of a `purpose`, as a form in a placeholder writes it.
function purpose_name(purpose::TemplatePurpose)::String
    if purpose == FileNamePurpose
        return "file_name"
    elseif purpose == TitlePurpose
        return "title"
    else
        return "description"
    end
end

# A parameter's name.
const PARAMETER_NAME_REGEX = r"^[A-Za-z_][A-Za-z0-9_]*$"

# The `template` filled with the `parameters` for the `purpose`, before it is made a safe file name.
function filled_text(
    template::AbstractString,
    parameters::AbstractDict{<:AbstractString},
    purpose::TemplatePurpose,
)::String
    text = IOBuffer()
    section_text = nothing
    is_empty_section = false
    index = firstindex(template)
    while index <= lastindex(template)
        character = template[index]
        if character == '{'
            end_index = findnext('}', template, index)
            if end_index === nothing
                throw(ArgumentError(template_message(template, "an unclosed {")))
            end
            placeholder = template[nextind(template, index):prevind(template, end_index)]
            value_text, is_empty_list = placeholder_text(template, placeholder, parameters, purpose)
            print(something(section_text, text), value_text)
            is_empty_section |= is_empty_list
            index = end_index
        elseif character == '['
            if section_text !== nothing
                throw(ArgumentError(template_message(template, "a [ inside a [...] section")))
            end
            section_text = IOBuffer()
            is_empty_section = false
        elseif character == ']'
            if section_text === nothing
                throw(ArgumentError(template_message(template, "a ] without a [")))
            end
            if !is_empty_section
                print(text, String(take!(section_text)))
            end
            section_text = nothing
        elseif character == '}'
            throw(ArgumentError(template_message(template, "a } without a {")))
        else
            print(something(section_text, text), character)
        end
        index = nextind(template, index)
    end
    if section_text !== nothing
        throw(ArgumentError(template_message(template, "an unclosed [")))
    end
    return String(take!(text))
end

# The text of a `placeholder` (the text between `{` and `}`), and whether its value is an empty list.
function placeholder_text(
    template::AbstractString,
    placeholder::AbstractString,
    parameters::AbstractDict{<:AbstractString},
    purpose::TemplatePurpose,
)::Tuple{String, Bool}
    name, form... = split(placeholder, ':')
    if !occursin(PARAMETER_NAME_REGEX, name) || length(form) > 1
        throw(ArgumentError(template_message(template, "a wrong placeholder {$(placeholder)}")))
    end
    if !haskey(parameters, name)
        throw(ArgumentError(template_message(template, "the missing parameter $(name)")))
    end
    value = parameters[name]
    if isempty(form)
        return value_text(template, name, value, purpose)
    elseif value isa TemplateNames
        return (names_text(value, form_purpose(template, form[1])), isempty(value.names))
    else
        throw(ArgumentError(template_message(template, "a form of the parameter $(name), which isn't a list of names")))
    end
end

# The purpose named by the `form` of a placeholder.
function form_purpose(template::AbstractString, form::AbstractString)::TemplatePurpose
    for purpose in instances(TemplatePurpose)
        if form == purpose_name(purpose)
            return purpose
        end
    end
    return throw(ArgumentError(template_message(template, "the unknown form $(form)")))
end

# The text of the `value` of the parameter `name` for a `purpose`, and whether it is an empty list.
function value_text(
    template::AbstractString,
    name::AbstractString,
    value::Any,
    purpose::TemplatePurpose,
)::Tuple{String, Bool}
    if value isa AbstractString
        return (String(value), false)
    elseif value isa Real
        if !isfinite(value)
            throw(ArgumentError(template_message(template, "the value $(value) of the parameter $(name)")))
        end
        return (javascript_number_text(Float64(value)), false)
    elseif value isa TemplateNames
        return (names_text(value, purpose), isempty(value.names))
    elseif value isa TemplatePart
        return (filled_text(value.templates[purpose], value.parameters, purpose), false)
    elseif value isa AbstractVector{<:TemplatePart}
        texts = String[filled_text(part.templates[purpose], part.parameters, purpose) for part in value]
        return (join(texts, purpose == FileNamePurpose ? "_" : " "), isempty(value))
    else
        throw(ArgumentError(template_message(template, "the parameter $(name) is a $(typeof(value))")))
    end
end

# The text of a list of `names` in a `form`: up to 2 are named, and more are counted.
function names_text(names::TemplateNames, form::TemplatePurpose)::String
    n_names = length(names.names)
    is_named = n_names <= 2
    if form == FileNamePurpose
        return is_named ? "of_$(join(names.names, "_"))" : "of_$(n_names)_$(names.counted)"
    elseif form == TitlePurpose
        return is_named ? join(names.names, ", ") : "$(n_names) $(names.counted)"
    else
        return is_named ? "of $(names.counted) $(join(names.names, ", "))" : "of $(n_names) $(names.counted)"
    end
end

# The text of a finite `value` as JavaScript's `String` writes it: the shortest digits which read back the same, in
# plain notation if the decimal exponent is from -6 to 20, and in scientific notation (`1e+21`, `1.5e-7`) otherwise.
function javascript_number_text(value::Float64)::String
    if iszero(value)
        return "0"
    elseif value < 0
        return "-" * javascript_number_text(-value)
    end
    # Julia's `string` writes the same shortest digits, as `100.0`, `1.5e-7` or `1.0e21`.
    mantissa, exponent_text... = split(string(value), 'e')
    integer_digits, fraction_digits = split(mantissa, '.')
    all_digits = integer_digits * fraction_digits
    # The value is `0.<digits> * 10^n_point_digits`, as in the specification of JavaScript.
    n_point_digits = length(integer_digits) + (isempty(exponent_text) ? 0 : parse(Int, exponent_text[1]))
    n_leading_zeros = length(all_digits) - length(lstrip(all_digits, '0'))
    digits = rstrip(all_digits[(n_leading_zeros + 1):end], '0')
    n_point_digits -= n_leading_zeros
    n_digits = length(digits)
    if n_digits <= n_point_digits <= 21
        return digits * "0"^(n_point_digits - n_digits)
    elseif 0 < n_point_digits <= 21
        return "$(digits[1:n_point_digits]).$(digits[(n_point_digits + 1):end])"
    elseif -6 < n_point_digits <= 0
        return "0." * "0"^(-n_point_digits) * digits
    else
        exponent = n_point_digits - 1
        mantissa_text = n_digits == 1 ? digits : "$(digits[1:1]).$(digits[2:end])"
        return "$(mantissa_text)e$(exponent < 0 ? "-" : "+")$(abs(exponent))"
    end
end

end  # module
