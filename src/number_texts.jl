"""
Write numbers as text, the same way in Julia and in a browser.

Each function rounds the exact binary value of the number. A tie rounds away from zero (e.g., `0.125` to `0.13` with 2
digits). A value which rounds to zero has no sign (never `-0.00`). A value which isn't finite is `NaN`, `Inf` or `-Inf`.
A large number has all its digits (never `1e+21`).
"""
module NumberTexts

import ..SomeGraphsSchema.DIGITS_PER_GROUP
import ..SomeGraphsSchema.DIGITS_SEPARATOR
import ..SomeGraphsSchema.EXPONENT_DIGITS
import ..SomeGraphsSchema.EXPONENT_MARK
import ..SomeGraphsSchema.INFINITY_TEXT
import ..SomeGraphsSchema.NAN_TEXT
import ..SomeGraphsSchema.NEGATIVE_INFINITY_TEXT
import ..SomeGraphsSchema.PERCENT_SIGN
import ..SomeGraphsSchema.number_text_body
import ..SomeGraphsSchema.percent_text_body
import ..SomeGraphsSchema.scientific_text_body
import ..Validations.Maybe

include_dependency(joinpath(@__DIR__, "number_texts.js"))

# The source of JavaScript functions giving the same text as the Julia functions of this module, for the same value:
# `number_text(value, digits, sigdigits, separated)`, `percent_text(value, digits, sigdigits, separated)`, and
# `scientific_text(value, digits, separated)`. An absent keyword is `null`. The JavaScript half of the hover formats
# includes this source.
const NUMBER_TEXTS_JAVASCRIPT = read(joinpath(@__DIR__, "number_texts.js"), String)

# The places between the groups of `DIGITS_PER_GROUP` digits of an integer, from the right.
const INTEGER_GROUPS_REGEX = Regex("(?<=[0-9])(?=(?:[0-9]{$(DIGITS_PER_GROUP)})+\$)")

# The body of the schema's `number_text`. The hover formats call it directly, with the `Float64` value a browser holds.
function number_text_body(
    value::Real;
    digits::Maybe{Integer} = nothing,
    sigdigits::Maybe{Integer} = nothing,
    separated::Bool = true,
)::String
    validate_text_digits(digits, sigdigits)
    special = special_text(value)
    if special !== nothing
        return special
    end
    if digits !== nothing
        text = place_point(round_scaled(value, digits), digits)
    else
        @assert sigdigits !== nothing
        if iszero(value)
            text = place_point(0, sigdigits - 1)
        else
            decimals = digits_decimals(value, sigdigits)
            text = place_point(round_scaled(value, decimals), decimals)
        end
    end
    return separated ? separate_digits(text) : text
end

# The body of the schema's `percent_text`. A value which isn't finite has no `%`.
function percent_text_body(
    value::Real;
    digits::Maybe{Integer} = nothing,
    sigdigits::Maybe{Integer} = nothing,
    separated::Bool = true,
)::String
    validate_text_digits(digits, sigdigits)
    special = special_text(value)
    if special !== nothing
        return special
    end
    # In `Float64`, as JavaScript multiplies, so a `Float32` value gives the same text in both.
    return number_text_body(100 * Float64(value); digits, sigdigits, separated) * PERCENT_SIGN
end

# The body of the schema's `scientific_text`. The exponent has at least 2 digits, which are never separated.
function scientific_text_body(value::Real; digits::Integer, separated::Bool = true)::String
    validate_text_digits(digits, nothing)
    special = special_text(value)
    if special !== nothing
        return special
    end
    scaled = 0
    power = 0
    if !iszero(value)
        decimals = digits_decimals(value, digits + 1)
        scaled = round_scaled(value, decimals)
        power = digits - decimals
    end
    mantissa = place_point(scaled, digits)
    exponent = (power < 0 ? "-" : "+") * lpad(string(abs(power)), EXPONENT_DIGITS, '0')
    return "$(separated ? separate_digits(mantissa) : mantissa)$(EXPONENT_MARK)$(exponent)"
end

# Throw an `ArgumentError` unless exactly one of `digits` and `sigdigits` is given, `digits` isn't negative, and
# `sigdigits` is positive.
function validate_text_digits(digits::Maybe{Integer}, sigdigits::Maybe{Integer})::Nothing
    if (digits === nothing) == (sigdigits === nothing)
        throw(ArgumentError("exactly one of digits and sigdigits must be given"))
    end
    if digits !== nothing && digits < 0
        throw(ArgumentError("negative digits: $(digits)"))
    end
    if sigdigits !== nothing && sigdigits <= 0
        throw(ArgumentError("non-positive sigdigits: $(sigdigits)"))
    end
    return nothing
end

# The text of a `value` which isn't finite, or `nothing` for a finite one.
function special_text(value::Real)::Maybe{String}
    if value isa AbstractFloat
        if isnan(value)
            return NAN_TEXT
        elseif isinf(value)
            return value > 0 ? INFINITY_TEXT : NEGATIVE_INFINITY_TEXT
        end
    end
    return nothing
end

# The bits needed for the parts of the exact rational value of `value * 10^decimals` are at most this many, for the
# arithmetic to use `Int128` rather than `BigInt`.
const MAX_INT128_BITS = 120

# The (finite) `value` times `10^decimals`, rounded to an integer, with ties away from zero. This is exact: it uses the
# exact rational value of the binary number.
function round_scaled(value::Real, decimals::Integer)::Integer
    # The `value` is `significand * 2^power_of_two / denominator`.
    significand, power_of_two, denominator = Base.decompose(value)
    if denominator < 0  # `Base.decompose` gives the sign of a negative float in its denominator.
        significand, denominator = -significand, -denominator
    end
    decimal_bits = ceil(Int, abs(decimals) * log2(10))
    numerator_bits = ndigits(significand; base = 2) + max(power_of_two, 0) + (decimals > 0 ? decimal_bits : 0)
    denominator_bits = ndigits(denominator; base = 2) + max(-power_of_two, 0) + (decimals < 0 ? decimal_bits : 0)
    if max(numerator_bits, denominator_bits) <= MAX_INT128_BITS
        return round_scaled(Int128, significand, power_of_two, denominator, decimals)
    else
        return round_scaled(BigInt, significand, power_of_two, denominator, decimals)
    end
end

function round_scaled(
    ::Type{T},
    significand::Integer,
    power_of_two::Integer,
    denominator::Integer,
    decimals::Integer,
)::T where {T <: Integer}
    numerator = T(significand)
    divisor = T(denominator)
    if decimals >= 0
        numerator *= T(10)^decimals
    else
        divisor *= T(10)^(-decimals)
    end
    if power_of_two >= 0
        numerator <<= power_of_two
    else
        divisor <<= -power_of_two
    end
    rounded, remainder = divrem(abs(numerator), divisor)
    if 2 * remainder >= divisor
        rounded += 1
    end
    return numerator < 0 ? -rounded : rounded
end

# The `decimals` for which the (nonzero, finite) `value` times `10^decimals`, rounded, has exactly `digits` digits. A
# floating estimate is corrected exactly, so it can't change the result.
function digits_decimals(value::Real, digits::Integer)::Int
    @assert digits <= 38  # So the bounds fit in an `Int128`.
    decimals = digits - 1 - floor(Int, log10(abs(Float64(value))))
    while true
        magnitude = abs(round_scaled(value, decimals))
        if magnitude >= Int128(10)^digits
            decimals -= 1
        elseif magnitude < Int128(10)^(digits - 1)
            decimals += 1
        else
            return decimals
        end
    end
end

# The text of `scaled * 10^-decimals`: a point before the last `decimals` digits, or trailing zeros if `decimals` is
# negative. A zero has no sign.
function place_point(scaled::Integer, decimals::Integer)::String
    sign = scaled < 0 ? "-" : ""
    digits = string(abs(scaled))
    if decimals <= 0
        return sign * (digits == "0" ? digits : digits * "0"^(-decimals))
    end
    digits = lpad(digits, decimals + 1, '0')
    return "$(sign)$(digits[1:(end - decimals)]).$(digits[(end - decimals + 1):end])"
end

# The `text` of a number, with its digits grouped by 3 on both sides of the decimal point: the integer digits from the
# right, and the fraction digits from the left. What follows them (an exponent, a percent sign) is left as is.
function separate_digits(text::AbstractString)::String
    parts = match(r"^([+-]?)([0-9]+)(?:\.([0-9]+))?(.*)$"s, text)
    if parts === nothing
        return String(text)  # UNTESTED
    end
    sign, integer, fraction, rest = parts.captures
    @assert integer !== nothing
    integer = replace(integer, INTEGER_GROUPS_REGEX => DIGITS_SEPARATOR)
    if fraction === nothing
        return "$(sign)$(integer)$(rest)"
    else
        fraction = join((String(chunk) for chunk in Iterators.partition(fraction, DIGITS_PER_GROUP)), DIGITS_SEPARATOR)
        return "$(sign)$(integer).$(fraction)$(rest)"
    end
end

end  # module
