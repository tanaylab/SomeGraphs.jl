"""
Utility functions for defining graph kinds. `SomeGraphs` doesn't re-export them, so `using SomeGraphs` doesn't bring
them into scope. You can safely ignore these unless you are implementing a new graph kind.
"""
module Utilities

export masked_values
export numeric_values
export prefer_data

using ..Validations
using ..Common

import .Validations.Maybe

# Pixels which a graph spends along each screen axis, each with what it is (for an error message).
const PixelsSpent = GenericSize{Vector{Pair{String, Int}}}

# A shallow copy of the `value` whose `field` is the `field_value` instead.
function with_field(value::T, field::Symbol, field_value::Any)::T where {T}
    return T((name == field ? field_value : getfield(value, name) for name in fieldnames(T))...)
end

"""
    numeric_values(values_data::Union{VectorTitledData, VectorOnlyData})::Maybe{AbstractVector{<:Real}}

The values of a [`VectorTitledData`](@ref SomeGraphs.SomeGraphsSchema.VectorTitledData) or a
[`VectorOnlyData`](@ref SomeGraphs.SomeGraphsSchema.VectorOnlyData) which was validated to be numeric.
"""
function numeric_values(values_data::Union{VectorTitledData, VectorOnlyData})::Maybe{AbstractVector{<:Real}}
    values = values_data.vector
    @assert values === nothing || values isa AbstractVector{<:Real}
    return values
end

"""
    masked_values(
        values::Maybe{AbstractVector},
        mask::Maybe{Union{AbstractVector{Bool}, BitVector}},
        order::Maybe{AbstractVector{<:Integer}},
    )::Maybe{AbstractVector}

Reorder the `values` by the `order` (if any) and keep only the entries whose `mask` is true (if any). The result is
shorter than the input when a mask is given.
"""
function masked_values(::Nothing, ::Any, ::Any)::Any
    return nothing
end

function masked_values(::Nothing, ::Nothing, ::Any)::Nothing
    return nothing
end

function masked_values(values::AbstractVector{T}, ::Nothing, ::Nothing)::AbstractVector{T} where {T}
    return values
end

function masked_values(
    values::AbstractVector{T},
    ::Nothing,
    order::AbstractVector{<:Integer},
)::AbstractVector{T} where {T}
    return values[order]
end

# Not inlined into the method below, which calls it, so the code a dynamic call needs is cached with native code.
@noinline function masked_values(
    values::AbstractVector{T},
    mask::Union{AbstractVector{Bool}, BitVector},
    ::Nothing,
)::AbstractVector{T} where {T}
    return values[mask]
end

function masked_values(
    values::AbstractVector{T},
    mask::Union{AbstractVector{Bool}, BitVector},
    order::AbstractVector{<:Integer},
)::AbstractVector{T} where {T}
    return masked_values(values[order], mask[order], nothing)
end

"""
    prefer_data(data_value::Any, configuration_value::Any)::Any

Return a value to use, prefering the data value to the configuration value.
"""
function prefer_data(data_value::Any, configuration_value::Any)::Any
    if data_value === nothing
        return configuration_value
    else
        return data_value
    end
end

end  # module
