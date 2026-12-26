nested_test("schema_converter") do
    nested_test("hover_formats") do
        nested_test("default") do
            @test SchemaConverter.schema_value(SomeGraphs.Common.DEFAULT_SOME_GRAPHS_HOVER_FORMAT) === nothing
            return nothing
        end

        nested_test("number") do
            schema_format =
                SchemaConverter.schema_value(some_graphs_value(number_format(; digits = 2, separated = false)))
            @test schema_format isa SomeGraphsSchema.NumberFormat
            @test (schema_format.digits, schema_format.sigdigits, schema_format.separated) == (2, nothing, false)
            return nothing
        end

        nested_test("percent") do
            schema_format = SchemaConverter.schema_value(some_graphs_value(percent_format(; sigdigits = 3)))
            @test schema_format isa SomeGraphsSchema.PercentFormat
            @test (schema_format.digits, schema_format.sigdigits, schema_format.separated) == (nothing, 3, true)
            return nothing
        end

        nested_test("scientific") do
            schema_format = SchemaConverter.schema_value(some_graphs_value(scientific_format(; digits = 1)))
            @test schema_format isa SomeGraphsSchema.ScientificFormat
            @test (schema_format.digits, schema_format.separated) == (1, true)
            return nothing
        end

        nested_test("log") do
            hover_format =
                some_graphs_value(log_hover_format(percent_format(; digits = 1); log_base = Log2Base, percent = true))
            schema_format = SchemaConverter.schema_value(hover_format)
            @test schema_format isa SomeGraphsSchema.LogFormat
            @test schema_format.format isa SomeGraphsSchema.PercentFormat
            @test (schema_format.log_base, schema_format.percent) == (SomeGraphsSchema.Log2Base, true)
            @test SchemaConverter.some_graphs_value(schema_format).javascript == hover_format.javascript
            return nothing
        end

        nested_test("unknown") do
            hover_format =
                SomeGraphs.Common.HoverFormat(string, "(() => {\nreturn (value) => String(value);\n})()", "%{value}")
            @test_throws "the JavaScript of a hover format is of no known format" SchemaConverter.schema_value(
                hover_format,
            )
            return nothing
        end

        nested_test("changed") do
            number_hover_format = some_graphs_value(number_format(; digits = 2))
            hover_format = SomeGraphs.Common.HoverFormat(
                string,
                "// changed\n" * number_hover_format.javascript,
                number_hover_format.plotly,
            )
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
        @test SchemaConverter.some_graphs_value(SomeGraphsSchema.EuclideanMetric) == Euclidean()
        @test SchemaConverter.some_graphs_value(SomeGraphsSchema.ManhattanMetric) == Cityblock()
        return nothing
    end

    # A field of the schema which SomeGraphs.jl's structs don't have can't come back unless it has its default value.
    nested_test("defaulted_field") do
        graph = distribution_graph(; distribution = DistributionData(; values = VectorValuesData(; vector = [1, 2, 3])))
        converted_graph = schema_graph(graph)
        @test some_graphs_graph(converted_graph) isa SomeGraphs.Distributions.DistributionGraph
        converted_graph.configuration.figure.font_family = "Courier"
        @test_throws "don't have: FigureConfiguration.font_family" some_graphs_graph(converted_graph)
        return nothing
    end

    return nothing
end
