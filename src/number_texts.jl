"""
Write numbers as text, the same way in Julia and in a browser.

Each function rounds the exact binary value of the number. A tie rounds away from zero (e.g., `0.125` to `0.13` with 2
digits). A value which rounds to zero has no sign (never `-0.00`). A value which isn't finite is `NaN`, `Inf` or `-Inf`.
A large number has all its digits (never `1e+21`).

[`NUMBER_TEXTS_JAVASCRIPT`](@ref) is the browser half: JavaScript functions which give the same text for the same value.
"""
module NumberTexts

export NUMBER_TEXTS_JAVASCRIPT
export number_text
export percent_text
export scientific_text

import ..SomeGraphsSchema.DIGITS_PER_GROUP
import ..SomeGraphsSchema.DIGITS_SEPARATOR
import ..SomeGraphsSchema.EXPONENT_DIGITS
import ..SomeGraphsSchema.EXPONENT_MARK
import ..SomeGraphsSchema.INFINITY_TEXT
import ..SomeGraphsSchema.NAN_TEXT
import ..SomeGraphsSchema.NEGATIVE_INFINITY_TEXT
import ..SomeGraphsSchema.PERCENT_SIGN
import ..Validations.Maybe

include_dependency(joinpath(@__DIR__, "number_texts.js"))

"""
The source of JavaScript functions giving the same text as the Julia functions of this module, for the same value:
`number_text(value, digits, sigdigits, separated)` as [`number_text`](@ref),
`percent_text(value, digits, sigdigits, separated)` as [`percent_text`](@ref), and
`scientific_text(value, digits, separated)` as [`scientific_text`](@ref). An absent keyword is `null`. Code which builds
text in a browser (e.g., a graph's hovers) includes this source.
"""
const NUMBER_TEXTS_JAVASCRIPT = read(joinpath(@__DIR__, "number_texts.js"), String)

# The places between the groups of `DIGITS_PER_GROUP` digits of an integer, from the right.
const INTEGER_GROUPS_REGEX = Regex("(?<=[0-9])(?=(?:[0-9]{$(DIGITS_PER_GROUP)})+\$)")

"""
    number_text(
        value::Real;
        digits::Maybe{Integer} = nothing,
        sigdigits::Maybe{Integer} = nothing,
        separated::Bool = true,
    )::String

The `value` as text. Exactly one of `digits` and `sigdigits` must be given, as in `round`.

With `digits`, the text has a fixed number of digits after the decimal point (e.g., `0.01` for `0.012345` with 2
digits).

With `sigdigits`, the text has that many significant digits (e.g., `0.0123` for `0.012345` with 3 digits). It has as
many digits after the decimal point as these need, so trailing zeros are kept (e.g., `25.0` for `25` with 3 digits). It
never uses scientific notation (e.g., `1230` for `1234` with 3 digits).

If `separated`, the digits are grouped by 3, with a narrow no-break space, on both sides of the decimal point (e.g.,
`12 345.678 9`, or `0.000 123`). This is a no-op for short numbers.

```jldoctest
using SomeGraphs

println(number_text(0.125; digits = 2))
println(number_text(1234.5; sigdigits = 3, separated = false))
println(number_text(-0.001; digits = 2))

# output

0.13
1230
0.00
```
"""
function number_text(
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

"""
    percent_text(
        value::Real;
        digits::Maybe{Integer} = nothing,
        sigdigits::Maybe{Integer} = nothing,
        separated::Bool = true,
    )::String

The `value` (a fraction) as a percent: the [`number_text`](@ref) of the percent (`100` times the `value`), with the same
keywords, followed by `%` (e.g., `25.0%` for `0.25` with 1 digit, or `0.123%` for `0.00123` with 3 significant digits).
A value which isn't finite has no `%`.

```jldoctest
using SomeGraphs

println(percent_text(0.25; digits = 1))
println(percent_text(0.00123; sigdigits = 3))

# output

25.0%
0.123%
```
"""
function percent_text(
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
    return number_text(100 * Float64(value); digits, sigdigits, separated) * PERCENT_SIGN
end

"""
    scientific_text(value::Real; digits::Integer, separated::Bool = true)::String

The `value` in scientific notation, with `digits` digits after the decimal point, and an exponent of at least 2 digits
(e.g., `1.23e-02` for `0.012345` with 2 digits). The digits of the mantissa are `separated` as in
[`number_text`](@ref); those of the exponent never are.

```jldoctest
using SomeGraphs

println(scientific_text(0.012345; digits = 2))
println(scientific_text(-98765.0; digits = 1))

# output

1.23e-02
-9.9e+04
```
"""
function scientific_text(value::Real; digits::Integer, separated::Bool = true)::String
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
