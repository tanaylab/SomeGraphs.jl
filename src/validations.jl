"""
Validate graph data. A [`ValidationContext`](@ref) is the path to a validated value, which [`location`](@ref) gives in
an error message.
"""
module Validations

export Validated
export ValidationContext
export location
export validate_is_above

import TanayLabUtilities.Maybe

"""
A context (path of field names and/or indices) leading to a validated value. A string indicates access of a data member,
an integer indicates accessing a vector or matrix element.
"""
const ValidationContext = Vector{Union{String, Int}}

"""
    location(context::ValidationContext)::AbstractString

Convert a [`ValidationContext`](@ref) to a string for error messages.
"""
function location(context::ValidationContext)::AbstractString
    text = String[]

    is_first = true
    last_is_index = false
    for entry in context
        if entry isa AbstractString
            if last_is_index
                push!(text, "]")
            end
            if !is_first && !startswith(entry, "[")
                push!(text, ".")
            end
            push!(text, entry)
            last_is_index = false
        else
            @assert !is_first
            if last_is_index
                push!(text, ", ")
            else
                push!(text, "[")
            end
            push!(text, string(entry))
            last_is_index = true
        end
        is_first = false
    end

    if last_is_index
        push!(text, "]")
    end

    return join(text)
end

"""
A common type for the parts of a graph.
"""
abstract type Validated end

"""
    validate_is_above(context::ValidationContext, value::Maybe{Real}, minimum::Real)::Nothing

Validate that a `value` is above some `minimum` (if it is specified).
"""
function validate_is_above(context::ValidationContext, value::Maybe{Real}, minimum::Real)::Nothing
    if value !== nothing && value <= minimum
        throw(ArgumentError("too low $(location(context)): $(value)\nis not above: $(minimum)"))
    end
    return nothing
end

end
