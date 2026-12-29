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
end
