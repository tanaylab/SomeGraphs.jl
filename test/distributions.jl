function test_distributions(  # UNTESTED
    setup::Function,
    graph::Graph,
    plurality::AbstractString,
    kind::AbstractString,
    test_kind::Maybe{AbstractString} = nothing,
)::Nothing
    if test_kind === nothing
        test_kind = kind
    end

    nested_test(test_kind) do
        setup()

        for (name, orientation) in (("vertical", VerticalValues), ("horizontal", HorizontalValues))
            nested_test(name) do
                graph.configuration.distribution.values_orientation = orientation

                nested_test("()") do
                    test_html(graph, "$(plurality).$(kind).$(name).html")
                    return nothing
                end

                nested_test("line") do
                    nested_test("~style") do
                        graph.configuration.distribution.line.style = DotLine
                        @test_throws "unsupported graph.configuration.distribution.line.style: DotLine" validate(
                            ValidationContext(["graph"]),
                            graph,
                        )
                    end

                    if kind == "histogram"
                        nested_test("~width") do
                            graph.configuration.distribution.line.width = 4
                            @test_throws chomp("""
                                               unsupported graph.configuration.distribution.line.width: 4.0
                                               for graph.configuration.distribution.style: HistogramDistribution
                                               """) validate(ValidationContext(["graph"]), graph)
                        end

                        nested_test("~fill") do
                            graph.configuration.distribution.line.is_filled = false
                            @test_throws chomp("""
                                         unsupported graph.configuration.distribution.line.is_filled: false
                                         for graph.configuration.distribution.style: HistogramDistribution
                                         """) validate(ValidationContext(["graph"]), graph)
                        end

                        nested_test("color") do
                            graph.configuration.distribution.line.color = "red"
                            test_html(graph, "$(plurality).$(kind).$(name).line.html")
                            return nothing
                        end
                    else
                        graph.configuration.distribution.line.color = "red"
                        graph.configuration.distribution.line.width = 4
                        graph.configuration.distribution.line.is_filled = false
                        test_html(graph, "$(plurality).$(kind).$(name).line.html")
                        return nothing
                    end
                end

                nested_test("!grid") do
                    graph.configuration.value_axis.show_grid = false
                    if startswith(kind, "cumulative")
                        graph.configuration.density_axis.show_grid = false
                    end
                    test_html(graph, "$(plurality).$(kind).$(name).!grid.html")
                    return nothing
                end

                nested_test("grid_color") do
                    graph.configuration.value_axis.grid_color = "red"
                    if startswith(kind, "cumulative")
                        graph.configuration.density_axis.grid_color = "red"
                    end
                    test_html(graph, "$(plurality).$(kind).$(name).grid_color.html")
                    return nothing
                end

                nested_test("ticks") do
                    graph.configuration.value_axis.show_ticks = false
                    if startswith(kind, "cumulative")
                        graph.configuration.density_axis.show_ticks = false
                    end
                    test_html(graph, "$(plurality).$(kind).$(name).!ticks.html")
                    return nothing
                end

                nested_test("log") do
                    nested_test("10") do
                        graph.configuration.value_axis.scale.log_base = Log10Base
                        test_html(graph, "$(plurality).$(kind).$(name).log10.html")
                        return nothing
                    end

                    nested_test("2") do
                        graph.configuration.value_axis.scale.log_base = Log2Base
                        test_html(graph, "$(plurality).$(kind).$(name).log2.html")
                        return nothing
                    end
                end

                if startswith(kind, "cumulative")
                    nested_test("descending") do
                        graph.configuration.distribution.cumulative_descending = true
                        test_html(graph, "$(plurality).$(kind).$(name).descending.html")
                        return nothing
                    end
                end

                nested_test("percent") do
                    graph.configuration.value_axis.scale.percent = true

                    nested_test("()") do
                        test_html(graph, "$(plurality).$(kind).$(name).percent.html")
                        return nothing
                    end

                    nested_test("log") do
                        nested_test("10") do
                            graph.configuration.value_axis.scale.log_base = Log10Base
                            test_html(graph, "$(plurality).$(kind).$(name).percent.log10.html")
                            return nothing
                        end

                        nested_test("2") do
                            graph.configuration.value_axis.scale.log_base = Log2Base
                            test_html(graph, "$(plurality).$(kind).$(name).percent.log2.html")
                            return nothing
                        end
                    end
                end

                # The value axis is shared by all the distributions, so the value bands apply to both pluralities. The
                # offsets have to lie in the range of the values, which is ten times smaller for the multiple
                # distributions.
                low_offset, middle_offset, high_offset = plurality == "distribution" ? (50, 80, 120) : (5, 8, 12)

                nested_test("value_lines") do
                    graph.configuration.value_bands.low.offset = low_offset
                    graph.data.value_bands.middle_offset = middle_offset
                    graph.configuration.value_bands.high.offset = high_offset

                    @assert !graph.configuration.value_bands.low.line.is_filled
                    @assert !graph.configuration.value_bands.middle.line.is_filled
                    @assert !graph.configuration.value_bands.high.line.is_filled

                    test_html(graph, "$(plurality).$(kind).$(name).value_lines.html")
                    return nothing
                end

                nested_test("value_fills") do
                    graph.configuration.value_bands.low.line.is_filled = true
                    graph.configuration.value_bands.middle.line.is_filled = true
                    graph.configuration.value_bands.high.line.is_filled = true

                    graph.configuration.value_bands.low.line.style = DashDotLine
                    graph.configuration.value_bands.middle.line.style = nothing
                    graph.configuration.value_bands.high.line.style = DashDotLine

                    graph.configuration.value_bands.low.line.color = "green"
                    graph.configuration.value_bands.middle.line.color = "red"
                    graph.configuration.value_bands.high.line.color = "blue"

                    graph.configuration.value_bands.low.offset = low_offset
                    graph.data.value_bands.high_offset = high_offset

                    test_html(graph, "$(plurality).$(kind).$(name).value_fills.html")
                    return nothing
                end

                if plurality == "distribution"
                    if startswith(kind, "cumulative")
                        nested_test("cumulative_lines") do
                            graph.configuration.cumulative_bands.low.offset = 0.25
                            graph.data.cumulative_bands.middle_offset = 0.5
                            graph.configuration.cumulative_bands.high.offset = 0.75

                            @assert !graph.configuration.cumulative_bands.low.line.is_filled
                            @assert !graph.configuration.cumulative_bands.middle.line.is_filled
                            @assert !graph.configuration.cumulative_bands.high.line.is_filled

                            test_html(graph, "$(plurality).$(kind).$(name).cumulative_lines.html")
                            return nothing
                        end

                        nested_test("cumulative_fills") do
                            graph.configuration.cumulative_bands.low.line.is_filled = true
                            graph.configuration.cumulative_bands.middle.line.is_filled = true
                            graph.configuration.cumulative_bands.high.line.is_filled = true

                            graph.configuration.cumulative_bands.low.line.style = DashDotLine
                            graph.configuration.cumulative_bands.middle.line.style = nothing
                            graph.configuration.cumulative_bands.high.line.style = DashDotLine

                            graph.configuration.cumulative_bands.low.line.color = "green"
                            graph.configuration.cumulative_bands.middle.line.color = "red"
                            graph.configuration.cumulative_bands.high.line.color = "blue"

                            graph.configuration.cumulative_bands.low.offset = 0.25
                            graph.data.cumulative_bands.high_offset = 0.75

                            test_html(graph, "$(plurality).$(kind).$(name).cumulative_fills.html")
                            return nothing
                        end
                    end

                elseif plurality == "distributions"
                    nested_test("names") do
                        graph.data.distributions[1].name = "Foo"
                        graph.data.distributions[2].name = "Bar"

                        nested_test("()") do
                            test_html(graph, "$(plurality).$(kind).$(name).names.html")
                            return nothing
                        end

                        nested_test("priorities") do
                            graph.data.order = [2, 1]
                            test_html(graph, "$(plurality).$(kind).$(name).names.priorities.html")
                            return nothing
                        end
                    end

                    nested_test("!gap") do
                        graph.configuration.sub_graphs.separate = false

                        if contains(kind, "box")
                            message = "overlay (no graph.configuration.sub_graphs.separate) " * "for box distributions"
                            @test_throws message validate(ValidationContext(["graph"]), graph)
                        else
                            nested_test("()") do
                                test_html(graph, "$(plurality).$(kind).$(name).!gap.html")
                                return nothing
                            end

                            nested_test("names") do
                                graph.data.distributions[1].name = "Foo"
                                graph.data.distributions[2].name = "Bar"
                                test_html(graph, "$(plurality).$(kind).$(name).!gap.names.html")
                                return nothing
                            end
                        end
                    end
                end
            end
        end
    end

    return nothing
end

nested_test("distribution") do
    graph = distribution_graph(;
        distribution = DistributionData(;
            values = VectorTitledData(;
                vector = [
            #! format: off
            79, 54, 74, 62, 85, 55, 88, 85, 51, 85, 54, 84, 78, 47, 83, 52, 62, 84, 52, 79, 51, 47, 78, 69, 74, 83,
            55, 76, 78, 79, 73, 77, 66, 80, 74, 52, 48, 80, 59, 90, 80, 58, 84, 58, 73, 83, 64, 53, 82, 59, 75, 90,
            54, 80, 54, 83, 71, 64, 77, 81, 59, 84, 48, 82, 60, 92, 78, 78, 65, 73, 82, 56, 79, 71, 62, 76, 60, 78,
            76, 83, 75, 82, 70, 65, 73, 88, 76, 80, 48, 86, 60, 90, 50, 78, 63, 72, 84, 75, 51, 82, 62, 88, 49, 83,
            81, 47, 84, 52, 86, 81, 75, 59, 89, 79, 59, 81, 50, 85, 59, 87, 53, 69, 77, 56, 88, 81, 45, 82, 55, 90,
            45, 83, 56, 89, 46, 82, 51, 86, 53, 79, 81, 60, 82, 77, 76, 59, 80, 49, 96, 53, 77, 77, 65, 81, 71, 70,
            81, 93, 53, 89, 45, 86, 58, 78, 66, 76, 63, 88, 52, 93, 49, 57, 77, 68, 81, 81, 73, 50, 85, 74, 55, 77,
            83, 83, 51, 78, 84, 46, 83, 55, 81, 57, 76, 84, 77, 81, 87, 77, 51, 78, 60, 82, 91, 53, 78, 46, 77, 84,
            49, 83, 71, 80, 49, 75, 64, 76, 53, 94, 55, 76, 50, 82, 54, 75, 78, 79, 78, 78, 70, 79, 70, 54, 86, 50,
            90, 54, 54, 77, 79, 64, 75, 47, 86, 63, 85, 82, 57, 82, 67, 74, 54, 83, 73, 73, 88, 80, 71, 83, 56, 79,
            78, 84, 58, 83, 43, 60, 75, 81, 46, 90, 46, 74, 140, 150,
            #! format: on
                ],
            ),
        ),
    )

    nested_test("show") do
        @test "$(graph)" == "DistributionGraph (use show_graph to show the graph)"
    end

    nested_test("entities") do
        @test distribution_entities(graph) === graph.data.distribution.points
    end

    nested_test("fields") do
        fields = distribution_axis_vector_fields(graph)
        @test fields.data.values === graph.data.distribution.values
        @test fields.data.entities === graph.data.distribution.points
        @test fields.configuration.axis === graph.configuration.value_axis
        return nothing
    end

    # The axis of the values can be zoomed or panned, and so can the density axis of a histogram, which shows ticks. The
    # density axis of any other style only lays out the width of the distribution.
    nested_test("fixed") do
        function fixed_axes()::Vector{String}
            layout = JSON.parse(graph_to_json(graph))["layout"]
            return sort!([
                key for
                (key, axis) in layout if occursin(r"^[xy]axis[0-9]*$", key) && get(axis, "fixedrange", false) === true
            ])
        end
        density_axis = graph.configuration.distribution.values_orientation == VerticalValues ? "xaxis" : "yaxis"

        graph.configuration.distribution.style = BoxDistribution
        @test fixed_axes() == [density_axis]

        graph.configuration.distribution.style = HistogramDistribution
        @test fixed_axes() == []
        return nothing
    end

    nested_test("mask") do
        n_values = length(graph.data.distribution.values.vector)

        nested_test("()") do
            graph.data.distribution.points.mask = [index % 3 != 0 for index in 1:n_values]
            test_html(graph, "distribution.mask.html")
            return nothing
        end

        nested_test("!hidden") do
            graph.data.distribution.points.mask = [index < n_values - 1 for index in 1:n_values]
            graph.configuration.value_axis.scale.include_hidden = false
            test_html(graph, "distribution.mask.!hidden.html")
            return nothing
        end
    end

    nested_test("hovers") do
        n_values = length(graph.data.distribution.values.vector)
        graph.data.distribution.points.hover_lines = [["V: $(index)" for index in 1:n_values]]

        nested_test("cumulative") do
            graph.configuration.distribution.style = CumulativeDistribution
            test_html(graph, "distribution.hovers.cumulative.html")
            return nothing
        end

        nested_test("box_outliers") do
            graph.configuration.distribution.style = BoxOutliersDistribution
            graph.data.distribution.hover = "Distribution"
            test_html(graph, "distribution.hovers.box_outliers.html")
            return nothing
        end
    end

    nested_test("invalid") do
        nested_test("!values") do
            graph.data.distribution.values.vector = nothing
            @test_throws "ArgumentError: must specify graph.data.distribution.values.vector" graph_to_figure(graph)
        end

        # A distribution has no order to its points, so an order of them has no meaning.
        nested_test("order") do
            graph.data.distribution.points.order = reverse(collect(1:length(graph.data.distribution.values.vector)))
            @test_throws "ArgumentError: no effect for specified graph.data.distribution.points.order" graph_to_figure(
                graph,
            )
        end

        nested_test("~values") do
            graph.data.distribution.values.vector = ["Foo"]
            @test_throws "ArgumentError: non-numeric graph.data.distribution.values.vector" graph_to_figure(graph)
        end

        nested_test("~mask") do
            graph.data.distribution.points.mask = [true, false]
            @test_throws chomp("""
                               ArgumentError: invalid length of graph.data.distribution.points.mask: 2
                               is different from length of graph.data.distribution.values.vector: 274
                               """) graph_to_figure(graph)
        end

        nested_test("~shown") do
            graph.data.distribution.is_shown = false
            @test_throws "ArgumentError: not is_shown graph.data.distribution" graph_to_figure(graph)
        end

        nested_test("~density_axis") do
            graph.configuration.density_axis.ticks_font.size = 20
            @test_throws chomp("""
                               ArgumentError: no effect for specified graph.configuration.density_axis.ticks_font.size
                               for graph.configuration.distribution.style: CurveDistribution
                               """) graph_to_figure(graph)
        end

        nested_test("~value_axis_position") do
            graph.configuration.value_axis.position = MinimumPosition
            @test_throws chomp("""
                               ArgumentError: no effect for specified graph.configuration.value_axis.position
                               for an axis which isn't positioned
                               """) graph_to_figure(graph)
        end

        nested_test("~density_axis_position") do
            graph.configuration.distribution.style = CumulativeDistribution
            graph.configuration.density_axis.position = MinimumPosition
            @test_throws chomp("""
                               ArgumentError: no effect for specified graph.configuration.density_axis.position
                               for an axis which isn't positioned
                               """) graph_to_figure(graph)
        end

        nested_test("~color") do
            graph.data.distribution.color = "Oobleck"
            @test_throws "ArgumentError: invalid graph.data.distribution.color: Oobleck" graph_to_figure(graph)
        end

        nested_test("!mask") do
            graph.data.distribution.points.mask = fill(false, length(graph.data.distribution.values.vector))
            @test_throws "ArgumentError: all entries hidden by graph.data.distribution.points.mask" graph_to_figure(
                graph,
            )
        end

        nested_test("~normalize") do
            graph.configuration.distribution.normalize = true
            @test_throws chomp("""
                               ArgumentError: specified graph.configuration.distribution.normalize
                               for graph.configuration.distribution.style: CurveDistribution
                               """) graph_to_figure(graph)
        end

        nested_test("~cumulative_descending") do
            graph.configuration.distribution.style = HistogramDistribution
            graph.configuration.distribution.cumulative_descending = true
            @test_throws chomp("""
                               ArgumentError: specified graph.configuration.distribution.cumulative_descending
                               for non-cumulative graph.configuration.distribution.style: HistogramDistribution
                               """) graph_to_figure(graph)
        end

        nested_test("~percent") do
            graph.configuration.distribution.style = HistogramDistribution
            graph.configuration.density_axis.scale.percent = true
            @test_throws chomp("""
                               ArgumentError: specified graph.configuration.density_axis.scale.percent
                               without graph.configuration.distribution.normalize
                               """) graph_to_figure(graph)
        end

        nested_test("~log") do
            graph.configuration.distribution.style = HistogramDistribution
            graph.configuration.density_axis.scale.log_base = Log10Base
            @test_throws(
                "ArgumentError: unsupported graph.configuration.density_axis.scale.log_base: Log10Base",
                graph_to_figure(graph)
            )
        end

        nested_test("~ticks_angle") do
            graph.configuration.distribution.style = HistogramDistribution
            graph.configuration.density_axis.ticks_angle = 91
            @test_throws chomp("""
                               ArgumentError: too high graph.configuration.density_axis.ticks_angle: 91.0
                               is not at most: 90
                               """) graph_to_figure(graph)
        end

        nested_test("~bands") do
            graph.configuration.cumulative_bands.middle.offset = 0.5
            @test_throws chomp("""
                               ArgumentError: specified graph.configuration.cumulative_bands
                               for non-cumulative graph.configuration.distribution.style: CurveDistribution
                               """) graph_to_figure(graph)
        end
    end

    for (name, style) in (
        ("curve", CurveDistribution),
        ("curve_box", CurveBoxDistribution),
        ("violin", ViolinDistribution),
        ("violin_box", ViolinBoxDistribution),
        ("box", BoxDistribution),
        ("box_outliers", BoxOutliersDistribution),
        ("histogram", HistogramDistribution),
    )
        test_distributions(graph, "distribution", name) do
            graph.configuration.distribution.style = style
            return nothing
        end
    end

    # The name titles the density axis, which has no ticks unless this is a histogram.
    nested_test("name") do
        graph.data.distribution.name = "Foo"
        test_html(graph, "distribution.name.html")
        return nothing
    end

    # Without a name, the density axis is titled by the `density_axis.title`, in its `title_font`, even with no ticks.
    nested_test("density_axis_title") do
        graph.configuration.density_axis.title = "Density"
        graph.configuration.density_axis.title_font.size = 20
        test_html(graph, "distribution.density_axis_title.html")
        return nothing
    end

    # The margin holds every line of the density axis's title.
    nested_test("density_axis_title_lines") do
        graph.configuration.density_axis.title = "Density<br>Axis<br>Title"
        test_html(graph, "distribution.density_axis_title_lines.html")
        return nothing
    end

    nested_test("cumulative") do
        for name in ("fractions", "percents", "counts")
            test_distributions(graph, "distribution", "cumulative.$(name)", name) do
                graph.configuration.distribution.style = CumulativeDistribution
                if name == "fractions"
                    graph.configuration.distribution.normalize = true
                elseif name == "percents"
                    graph.configuration.distribution.normalize = true
                    graph.configuration.density_axis.scale.percent = true
                else
                    @assert name == "counts"
                    graph.data.distribution.name = "Counts"
                end
                return nothing
            end
        end

        # The range is given in fractions, like the values, and shown in percents.
        nested_test("percents_range") do
            graph.configuration.distribution.style = CumulativeDistribution
            graph.configuration.distribution.normalize = true
            graph.configuration.density_axis.scale.percent = true
            graph.configuration.density_axis.scale.minimum = 0.25
            graph.configuration.density_axis.scale.maximum = 0.75
            test_html(graph, "distribution.cumulative.percents.range.html")
            return nothing
        end
    end

    nested_test("histogram_density") do
        graph.configuration.distribution.style = HistogramDistribution

        for (name, orientation) in (("vertical", VerticalValues), ("horizontal", HorizontalValues))
            nested_test(name) do
                graph.configuration.distribution.values_orientation = orientation

                nested_test("normalize") do
                    graph.configuration.distribution.normalize = true
                    test_html(graph, "distribution.histogram_density.$(name).normalize.html")
                    return nothing
                end

                nested_test("percent") do
                    graph.configuration.distribution.normalize = true
                    graph.configuration.density_axis.scale.percent = true

                    nested_test("()") do
                        test_html(graph, "distribution.histogram_density.$(name).percent.html")
                        return nothing
                    end

                    # The range is given in fractions, like the values, and shown in percents.
                    nested_test("range") do
                        graph.configuration.density_axis.scale.minimum = 0
                        graph.configuration.density_axis.scale.maximum = 0.5
                        test_html(graph, "distribution.histogram_density.$(name).percent.range.html")
                        return nothing
                    end
                end

                nested_test("ticks_angle") do
                    graph.configuration.density_axis.ticks_angle = 45
                    test_html(graph, "distribution.histogram_density.$(name).ticks_angle.html")
                    return nothing
                end

                nested_test("range") do
                    graph.configuration.density_axis.scale.minimum = 0
                    graph.configuration.density_axis.scale.maximum = 50
                    test_html(graph, "distribution.histogram_density.$(name).range.html")
                    return nothing
                end
            end
        end
    end
end

nested_test("distributions") do
    graph = distributions_graph(;
        distributions = [
            #! format: off
            DistributionData(; values = VectorTitledData(; vector = [
                0.75, 5.25, 5.5, 6, 6.2, 6.6, 6.80, 7.0, 7.2, 7.5, 7.5, 7.75, 8.15, 8.15, 8.65, 8.93, 9.2, 9.5, 10,
                10.25, 11.5, 12, 16, 20.90, 22.3, 23.25,
            ])), DistributionData(; values = VectorTitledData(; vector = [
                79, 54, 74, 62, 85, 55, 88, 85, 51, 85, 54, 84, 78, 47, 83, 52, 62, 84, 52, 79, 51, 47, 78, 69, 74,
                83, 55, 76, 78, 79, 73, 77, 66, 80, 74, 52, 48, 80, 59, 90, 80, 58, 84, 58, 73, 83, 64, 53, 82, 59,
                75, 90, 54, 80, 54, 83, 71, 64, 77, 81, 59, 84, 48, 82, 60, 92, 78, 78, 65, 73, 82, 56, 79, 71, 62,
                76, 60, 78, 76, 83, 75, 82, 70, 65, 73, 88, 76, 80, 48, 86, 60, 90, 50, 78, 63, 72, 84, 75, 51, 82,
                62, 88, 49, 83, 81, 47, 84, 52, 86, 81, 75, 59, 89, 79, 59, 81, 50, 85, 59, 87, 53, 69, 77, 56, 88,
                81, 45, 82, 55, 90, 45, 83, 56, 89, 46, 82, 51, 86, 53, 79, 81, 60, 82, 77, 76, 59, 80, 49, 96, 53,
                77, 77, 65, 81, 71, 70, 81, 93, 53, 89, 45, 86, 58, 78, 66, 76, 63, 88, 52, 93, 49, 57, 77, 68, 81,
                81, 73, 50, 85, 74, 55, 77, 83, 83, 51, 78, 84, 46, 83, 55, 81, 57, 76, 84, 77, 81, 87, 77, 51, 78,
                60, 82, 91, 53, 78, 46, 77, 84, 49, 83, 71, 80, 49, 75, 64, 76, 53, 94, 55, 76, 50, 82, 54, 75, 78,
                79, 78, 78, 70, 79, 70, 54, 86, 50, 90, 54, 54, 77, 79, 64, 75, 47, 86, 63, 85, 82, 57, 82, 67, 74,
                54, 83, 73, 73, 88, 80, 71, 83, 56, 79, 78, 84, 58, 83, 43, 60, 75, 81, 46, 90, 46, 74, 140, 150,
            ] ./ 10.0))
            #! format: on
        ],
    )

    nested_test("fields") do
        fields = distribution_part_fields(graph; index = 2).values
        @test fields.data.values === graph.data.distributions[2].values
        @test fields.data.entities === graph.data.distributions[2].points
        @test fields.configuration.axis === graph.configuration.value_axis

        distribution = DistributionData(; name = "Baz")
        part = add_distribution!(graph, distribution)
        @test part.index == 3
        @test part.data === distribution
        @test graph.data.distributions[3] === distribution
        @test part.values.data.values === distribution.values

        part = add_distribution!(graph)
        @test part.index == 4
        part.data.values.vector = [0, 1]
        @test graph.data.distributions[4].values.vector == [0, 1]
        return nothing
    end

    nested_test("part") do
        part = distribution_part_fields(graph; index = 2)
        @test part.graph === graph
        @test part.data === graph.data.distributions[2]
        @test part.index == 2

        # The entities are offered as `entities` whatever the part calls them.
        @test part.entities === graph.data.distributions[2].points
        @test part.points === graph.data.distributions[2].points
        @test issubset((:graph, :data, :index, :entities), propertynames(part))
        @test !(:points in propertynames(part))

        # A distribution has only a values role.
        @test_throws "ArgumentError: no x role for DistributionData" part.x

        # A role pairs the values and entities of the part with the axis they are shown along.
        @test part.values.data.values === graph.data.distributions[2].values
        @test part.values.data.entities === graph.data.distributions[2].points
        @test part.values.configuration.axis === graph.configuration.value_axis

        part.name = "Foo"
        part.is_shown = false
        @test graph.data.distributions[2].name == "Foo"
        @test !graph.data.distributions[2].is_shown

        @test_throws "ArgumentError: can't set index of a PartFields" part.index = 1
        @test_throws chomp("""
                           ArgumentError: can't set the values role of a PartFields
                           set its .data.values instead
                           """) part.values = 1
        return nothing
    end

    nested_test("nothing") do
        graph.data.distributions[1].name = "Foo"
        graph.data.distributions[2].color = "red"
        test_html(graph, "distributions.nothing.html")
        return nothing
    end

    nested_test("mask") do
        n_values = length(graph.data.distributions[2].values.vector)

        nested_test("()") do
            graph.data.distributions[2].points.mask = [index % 3 != 0 for index in 1:n_values]
            test_html(graph, "distributions.mask.html")
            return nothing
        end

        nested_test("!hidden") do
            graph.data.distributions[2].points.mask = [index < n_values - 1 for index in 1:n_values]
            graph.configuration.value_axis.scale.include_hidden = false
            test_html(graph, "distributions.mask.!hidden.html")
            return nothing
        end
    end

    nested_test("hovers") do
        graph.configuration.distribution.style = CumulativeDistribution
        graph.data.distributions[1].hover = "Foo"

        nested_test("()") do
            n_values = length(graph.data.distributions[2].values.vector)
            graph.data.distributions[2].points.hover_lines = [["V: $(index)" for index in 1:n_values]]
            test_html(graph, "distributions.hovers.html")
            return nothing
        end

        nested_test("repeated") do
            n_values = length(graph.data.distributions[1].values.vector)
            graph.data.distributions[1].points.hover_lines =
                [[index == 1 ? "Foo" : "V: $(index)" for index in 1:n_values]]
            test_html(graph, "distributions.hovers.repeated.html")
            return nothing
        end
    end

    # Overlaid, the inner density axis is titled by the `density_axis.title` when the data gives it no title.
    nested_test("density_axis_title") do
        graph.configuration.sub_graphs.separate = false
        graph.configuration.distribution.style = HistogramDistribution
        graph.configuration.density_axis.title = "Density"
        test_html(graph, "distributions.density_axis_title.html")
        return nothing
    end

    # Which fields of the configuration are specified (differ from their defaults), and which have an effect.
    nested_test("relevant_fields") do
        configuration = graph.configuration
        configuration.distribution.style = CurveDistribution

        @test !is_specified_field(configuration; path = "series_axis.ticks_angle")
        configuration.series_axis.ticks_angle = 45
        @test is_specified_field(configuration; path = "series_axis.ticks_angle")

        @test is_relevant_field(configuration; path = "series_axis.ticks_angle")
        @test !is_relevant_field(configuration; path = "series_axis.scale.percent")
        @test is_relevant_field(configuration; path = "value_axis.show_grid")
        @test !is_relevant_field(configuration; path = "value_axis.position")
        @test !is_relevant_field(configuration; path = "density_axis.scale.ticks_digits")
        @test !is_relevant_field(configuration; path = "density_axis.title")
        @test is_relevant_field(configuration; path = "figure.margins.left")
        @test is_relevant_field(configuration; path = "figure")

        configuration.sub_graphs.separate = false
        @test !is_relevant_field(configuration; path = "series_axis.ticks_angle")
        @test is_relevant_field(configuration; path = "density_axis.title")

        @test_throws "ArgumentError: not a leaf field of an axis: density_axis.ticks_font" is_relevant_field(
            configuration;
            path = "density_axis.ticks_font",
        )
        return nothing
    end

    nested_test("!shown") do
        graph.data.distributions[1].name = "Foo"
        graph.data.distributions[2].name = "Bar"
        graph.data.distributions[1].is_shown = false
        test_html(graph, "distributions.!shown.html")
        return nothing
    end

    nested_test("invalid") do
        nested_test("~density_axis") do
            graph.configuration.density_axis.ticks_font.size = 20
            @test_throws chomp("""
                               ArgumentError: no effect for specified graph.configuration.density_axis.ticks_font.size
                               for graph.configuration.distribution.style: CurveDistribution
                               """) graph_to_figure(graph)
        end

        nested_test("~value_axis_position") do
            graph.configuration.value_axis.position = MinimumPosition
            @test_throws chomp("""
                               ArgumentError: no effect for specified graph.configuration.value_axis.position
                               for an axis which isn't positioned
                               """) graph_to_figure(graph)
        end

        nested_test("~density_axis_position") do
            graph.configuration.distribution.style = CumulativeDistribution
            graph.configuration.density_axis.position = MinimumPosition
            @test_throws chomp("""
                               ArgumentError: no effect for specified graph.configuration.density_axis.position
                               for an axis which isn't positioned
                               """) graph_to_figure(graph)
        end

        nested_test("~series_axis_position") do
            graph.configuration.series_axis.position = MinimumPosition
            @test_throws chomp("""
                               ArgumentError: no effect for specified graph.configuration.series_axis.position
                               for an axis which isn't positioned
                               """) graph_to_figure(graph)
        end

        nested_test("~percent") do
            graph.configuration.distribution.style = HistogramDistribution
            graph.configuration.density_axis.scale.percent = true
            @test_throws chomp("""
                               ArgumentError: specified graph.configuration.density_axis.scale.percent
                               without graph.configuration.distribution.normalize
                               """) graph_to_figure(graph)
        end

        nested_test("!distributions") do
            empty!(graph.data.distributions)
            @test_throws "ArgumentError: empty vector graph.data.distributions" graph_to_figure(graph)
        end

        nested_test("!values") do
            empty!(graph.data.distributions[1].values.vector)
            @test_throws "ArgumentError: empty vector graph.data.distributions[1].values.vector" graph_to_figure(graph)
        end

        nested_test("~order") do
            graph.data.order = [1]
            @test_throws chomp("""
                               ArgumentError: invalid length of graph.data.order: 1
                               is different from length of graph.data.distributions: 2
                               """) graph_to_figure(graph)
        end

        nested_test("~values_titles") do
            graph.data.distributions[1].values.title = "Foo"
            graph.data.distributions[2].values.title = "Bar"
            @test_throws chomp("""
                               ArgumentError: conflicting graph.data.distributions[2].values.title: Bar
                               is different from graph.data.distributions[1].values.title: Foo
                               """) graph_to_figure(graph)
        end

        nested_test("~both_titles") do
            graph.data.density_axis_title = "Density"
            graph.data.series_axis_title = "Series"
            @test_throws chomp("""
                               ArgumentError: can't specify both graph.data.density_axis_title: Density
                               and graph.data.series_axis_title: Series
                               """) graph_to_figure(graph)
        end

        nested_test("~series_axis_title") do
            graph.configuration.sub_graphs.separate = false
            graph.data.series_axis_title = "Series"
            @test_throws chomp("""
                               ArgumentError: can't specify graph.data.series_axis_title: Series
                               for overlay (no graph.configuration.sub_graphs.separate)
                               """) graph_to_figure(graph)
        end

        nested_test("~series_axis_numeric") do
            graph.configuration.series_axis.scale.percent = true
            @test_throws chomp("""
                               ArgumentError: no effect for specified graph.configuration.series_axis.scale.percent
                               for the cross-series names
                               """) graph_to_figure(graph)
        end

        nested_test("~series_axis_grid") do
            graph.configuration.series_axis.show_grid = false
            @test_throws chomp("""
                               ArgumentError: no effect for specified graph.configuration.series_axis.show_grid
                               for the cross-series names
                               """) graph_to_figure(graph)
        end

        nested_test("~series_axis_overlay") do
            graph.configuration.sub_graphs.separate = false
            graph.configuration.series_axis.ticks_angle = 45
            @test_throws chomp("""
                               ArgumentError: no effect for specified graph.configuration.series_axis.ticks_angle
                               for overlay (no graph.configuration.sub_graphs.separate)
                               """) graph_to_figure(graph)
        end

        # Each separate sub-graph is at least its minimal size along the density axis, so the figure grows to fit them,
        # and an explicit size too small for them is an error.
        nested_test("minimal_size") do
            graph.configuration.sub_graphs.minimal_size = 400
            n_distributions = length(graph.data.distributions)
            dimension = graph.configuration.distribution.values_orientation == VerticalValues ? :width : :height
            @test getfield(final_sizes(graph).net_data, dimension) >= 400 * n_distributions
            setfield!(graph.configuration.figure.size, dimension, 450)
            @test_throws "ArgumentError: too low graph.configuration.figure.size.$(dimension): 450" graph_to_figure(
                graph,
            )
            return nothing
        end

        nested_test("~density_axis_title") do
            graph.configuration.distribution.style = HistogramDistribution
            graph.configuration.density_axis.title_font.size = 20
            @test_throws chomp("""
                               ArgumentError: no effect for specified graph.configuration.density_axis.title_font.size
                               with graph.configuration.sub_graphs.separate
                               """) graph_to_figure(graph)
        end

        nested_test("~log") do
            graph.configuration.distribution.style = HistogramDistribution
            graph.configuration.density_axis.scale.log_base = Log10Base
            @test_throws(
                "ArgumentError: unsupported graph.configuration.density_axis.scale.log_base: Log10Base",
                graph_to_figure(graph)
            )
        end

        nested_test("~color") do
            graph.data.distributions[2].color = "Oobleck"
            @test_throws "ArgumentError: invalid graph.data.distributions[2].color: Oobleck" graph_to_figure(graph)
        end

        nested_test("!mask") do
            graph.data.distributions[2].points.mask = fill(false, length(graph.data.distributions[2].values.vector))

            nested_test("shown") do
                message = "ArgumentError: all entries hidden by graph.data.distributions[2].points.mask"
                @test_throws message graph_to_figure(graph)
            end

            nested_test("hidden") do
                graph.data.distributions[2].is_shown = false
                @test validate(ValidationContext(["graph"]), graph) === nothing
            end
        end

        nested_test("!is_shown") do
            graph.data.distributions[1].is_shown = false
            graph.data.distributions[2].is_shown = false
            @test_throws "ArgumentError: no is_shown graph.data.distributions" graph_to_figure(graph)
        end
    end

    for (name, style) in (
        ("curve", CurveDistribution),
        ("curve_box", CurveBoxDistribution),
        ("violin", ViolinDistribution),
        ("violin_box", ViolinBoxDistribution),
        ("box", BoxDistribution),
        ("histogram", HistogramDistribution),
    )
        test_distributions(graph, "distributions", name) do
            graph.configuration.distribution.style = style
            return nothing
        end
    end

    nested_test("cumulative") do
        for name in ("fractions", "percents", "counts")
            test_distributions(graph, "distributions", "cumulative.$(name)", name) do
                graph.configuration.distribution.style = CumulativeDistribution
                if name == "fractions"
                    graph.configuration.distribution.normalize = true
                elseif name == "percents"
                    graph.configuration.distribution.normalize = true
                    graph.configuration.density_axis.scale.percent = true
                else
                    @assert name == "counts"
                end
                return nothing
            end
        end
    end

    nested_test("series_axis") do
        graph.configuration.distribution.style = BoxDistribution
        graph.data.distributions[1].name = "Foo"
        graph.data.distributions[2].name = "Bar"

        for (name, orientation) in (("vertical", VerticalValues), ("horizontal", HorizontalValues))
            nested_test(name) do
                graph.configuration.distribution.values_orientation = orientation

                nested_test("ticks_angle") do
                    graph.configuration.series_axis.ticks_angle = 45
                    test_html(graph, "distributions.series_axis.$(name).ticks_angle.html")
                    return nothing
                end

                nested_test("title") do
                    graph.data.series_axis_title = "Series"
                    test_html(graph, "distributions.series_axis.$(name).title.html")
                    return nothing
                end

                # The margin holds every line of the title, beyond the names.
                nested_test("lines") do
                    graph.data.series_axis_title = "Series<br>Axis<br>Title"
                    test_html(graph, "distributions.series_axis.$(name).lines.html")
                    return nothing
                end

                nested_test("fonts") do
                    graph.data.series_axis_title = "Series"
                    graph.configuration.series_axis.ticks_font.size = 20
                    graph.configuration.series_axis.title_font.size = 24
                    test_html(graph, "distributions.series_axis.$(name).fonts.html")
                    return nothing
                end

                nested_test("!ticks") do
                    graph.configuration.series_axis.show_ticks = false

                    nested_test("()") do
                        test_html(graph, "distributions.series_axis.$(name).!ticks.html")
                        return nothing
                    end

                    nested_test("title") do
                        graph.data.series_axis_title = "Series"
                        test_html(graph, "distributions.series_axis.$(name).!ticks.title.html")
                        return nothing
                    end
                end
            end
        end
    end

    nested_test("histogram_density") do
        graph.configuration.distribution.style = HistogramDistribution
        graph.configuration.density_axis.scale.minimum = 0
        graph.configuration.density_axis.scale.maximum = 50

        for (name, orientation) in (("vertical", VerticalValues), ("horizontal", HorizontalValues))
            nested_test(name) do
                graph.configuration.distribution.values_orientation = orientation
                test_html(graph, "distributions.histogram_density.$(name).range.html")
                return nothing
            end
        end
    end
end
