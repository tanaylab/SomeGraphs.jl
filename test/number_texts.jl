nested_test("number_texts") do
    nested_test("number_text") do
        nested_test("digits") do
            @test number_text_body(0.125; digits = 2) == "0.13"
            @test number_text_body(-0.125; digits = 2) == "-0.13"
            @test number_text_body(2.5; digits = 0) == "3"
            @test number_text_body(3; digits = 1) == "3.0"
            @test number_text_body(-0.001; digits = 2) == "0.00"
            @test number_text_body(-0.0; digits = 2) == "0.00"
            @test number_text_body(1e21; digits = 2, separated = false) == "1000000000000000000000.00"
            @test number_text_body(12345.6789; digits = 4) == "12\u202f345.678\u202f9"
            return nothing
        end

        nested_test("sigdigits") do
            @test number_text_body(9.996; sigdigits = 3) == "10.0"
            @test number_text_body(1234; sigdigits = 3, separated = false) == "1230"
            @test number_text_body(25; sigdigits = 3) == "25.0"
            @test number_text_body(0.0; sigdigits = 3) == "0.00"
            @test number_text_body(0.000123; sigdigits = 3) == "0.000\u202f123"
            @test number_text_body(-1e-10; sigdigits = 2, separated = false) == "-0.00000000010"
            # Its floating `log10` rounds up to exactly 3, so the estimated decimal point is corrected.
            @test number_text_body(prevfloat(1000.0); sigdigits = 17, separated = false) == "999.99999999999989"
            return nothing
        end

        nested_test("special") do
            @test number_text_body(NaN; digits = 2) == "NaN"
            @test number_text_body(Inf; digits = 2) == "Inf"
            @test number_text_body(-Inf; sigdigits = 3) == "-Inf"
            return nothing
        end

        return nothing
    end

    nested_test("percent_text") do
        @test percent_text_body(0.25; digits = 1) == "25.0%"
        @test percent_text_body(0.00123; sigdigits = 3) == "0.123%"
        @test percent_text_body(-Inf; digits = 1) == "-Inf"
        return nothing
    end

    nested_test("scientific_text") do
        @test scientific_text_body(0.012345; digits = 2) == "1.23e-02"
        @test scientific_text_body(-98765.0; digits = 1) == "-9.9e+04"
        @test scientific_text_body(9.96; digits = 1) == "1.0e+01"
        @test scientific_text_body(0; digits = 2) == "0.00e+00"
        @test scientific_text_body(1.23456e123; digits = 3) == "1.235e+123"
        @test scientific_text_body(NaN; digits = 2) == "NaN"
        return nothing
    end

    # The browser half gives the same text for the same values, with each combination of keywords. The values include
    # exact ties, negatives, zeros, carries, large and tiny magnitudes, and values exactly representable as `Float32`.
    nested_test("javascript") do
        random = Random.MersenneTwister(1)
        values = Float64[
            0.0,
            -0.0,
            NaN,
            Inf,
            -Inf,
            0.125,
            -0.125,
            2.5,
            -2.5,
            1.005,
            9.995,
            9.9996,
            99.95,
            1234.5,
            1e21,
            1e15 + 0.5,
            123456789012.0,
            1e-300,
            5e-324,
            prevfloat(1000.0),
            nextfloat(1000.0),
            [Float64(Float32(randn(random) * 10.0 ^ rand(random, -6:6))) for _ in 1:40]...,
            [randn(random) * 10.0 ^ rand(random, -9:12) for _ in 1:120]...,
            [index / 16 * 10.0 ^ rand(random, -3:3) for index in -20:20]...,
        ]

        calls = Tuple{Function, String}[]
        for separated in (true, false)
            for digits in 0:4
                push!(
                    calls,
                    (
                        value -> number_text_body(value; digits, separated),
                        "number_text(v, $(digits), null, $(separated))",
                    ),
                )
                push!(
                    calls,
                    (
                        value -> percent_text_body(value; digits, separated),
                        "percent_text(v, $(digits), null, $(separated))",
                    ),
                )
                push!(
                    calls,
                    (
                        value -> scientific_text_body(value; digits, separated),
                        "scientific_text(v, $(digits), $(separated))",
                    ),
                )
            end
            for sigdigits in 1:6
                push!(
                    calls,
                    (
                        value -> number_text_body(value; sigdigits, separated),
                        "number_text(v, null, $(sigdigits), $(separated))",
                    ),
                )
                push!(
                    calls,
                    (
                        value -> percent_text_body(value; sigdigits, separated),
                        "percent_text(v, null, $(sigdigits), $(separated))",
                    ),
                )
            end
        end

        literals = [
            isnan(value) ? "NaN" : isinf(value) ? (value > 0 ? "Infinity" : "-Infinity") : repr(value) for
            value in values
        ]
        program = """
            $(NUMBER_TEXTS_JAVASCRIPT)
            const values = [$(join(literals, ", "))];
            const calls = [$(join(("(v) => $(call)" for (_, call) in calls), ", "))];
            for (const v of values) {
              for (const call of calls) {
                console.log(call(v));
              }
            }
            """
        javascript_texts = split(chomp(read(`$(NodeJS_22_jll.node()) -e $(program)`, String)), "\n")
        julia_texts = [julia_call(value) for value in values for (julia_call, _) in calls]
        mismatches = [
            (
                values[div(index - 1, length(calls)) + 1],
                calls[mod(index - 1, length(calls)) + 1][2],
                julia_text,
                javascript_text,
            ) for (index, (julia_text, javascript_text)) in enumerate(zip(julia_texts, javascript_texts)) if
            julia_text != javascript_text
        ]
        @test length(javascript_texts) == length(julia_texts)
        @test isempty(mismatches)
        return nothing
    end
end
