nested_test("schema_converter") do
    nested_test("hover_formats") do
        nested_test("default") do
            @test SchemaConverter.schema_value(DEFAULT_HOVER_FORMAT) === nothing
            return nothing
        end

        nested_test("number") do
            schema_format = SchemaConverter.schema_value(number_format(; digits = 2, separated = false))
            @test schema_format isa SomeGraphsSchema.NumberFormat
            @test (schema_format.digits, schema_format.sigdigits, schema_format.separated) == (2, nothing, false)
            return nothing
        end

        nested_test("percent") do
            schema_format = SchemaConverter.schema_value(percent_format(; sigdigits = 3))
            @test schema_format isa SomeGraphsSchema.PercentFormat
            @test (schema_format.digits, schema_format.sigdigits, schema_format.separated) == (nothing, 3, true)
            return nothing
        end

        nested_test("scientific") do
            schema_format = SchemaConverter.schema_value(scientific_format(; digits = 1))
            @test schema_format isa SomeGraphsSchema.ScientificFormat
            @test (schema_format.digits, schema_format.separated) == (1, true)
            return nothing
        end

        nested_test("log") do
            hover_format = log_hover_format(percent_format(; digits = 1); log_base = Log2Base, percent = true)
            schema_format = SchemaConverter.schema_value(hover_format)
            @test schema_format isa SomeGraphsSchema.LogFormat
            @test schema_format.format isa SomeGraphsSchema.PercentFormat
            @test (schema_format.log_base, schema_format.percent) == (SomeGraphsSchema.Log2Base, true)
            return nothing
        end

        nested_test("unknown") do
            hover_format = HoverFormat(string, "(() => {\nreturn (value) => String(value);\n})()", "%{value}")
            @test_throws "the JavaScript of a hover format is of no known format" SchemaConverter.schema_value(
                hover_format,
            )
            return nothing
        end

        nested_test("changed") do
            number_hover_format = number_format(; digits = 2)
            hover_format =
                HoverFormat(string, "// changed\n" * number_hover_format.javascript, number_hover_format.plotly)
            @test_throws "a hover format which the schema doesn't have" SchemaConverter.schema_value(hover_format)
            return nothing
        end

        return nothing
    end

    nested_test("metrics") do
        @test SchemaConverter.schema_value(Euclidean()) === SomeGraphsSchema.EuclideanMetric
        @test SchemaConverter.schema_value(CorrDist()) === SomeGraphsSchema.CorrelationMetric
        @test SchemaConverter.schema_value(CosineDist()) === SomeGraphsSchema.CosineMetric
        @test SchemaConverter.schema_value(Cityblock()) === SomeGraphsSchema.ManhattanMetric
        @test_throws "a metric which the schema doesn't have" SchemaConverter.schema_value(Chebyshev())
        return nothing
    end

    return nothing
end
