nested_test("bars") do
    graph = bars_graph(; values = VectorValuesData(; vector = collect(0:3) .- 1))

    nested_test("entities") do
        @test bars_entities(graph) === graph.data.bars
    end

    # By default, the line of the bar axis is at the zero of the values.
    nested_test("position") do
        nested_test("edge") do
            graph.configuration.bar_axis.position = EdgePosition
            test_html(graph, "bars.position.edge.html")
            return nothing
        end

        nested_test("minimum") do
            graph.configuration.bar_axis.position = MinimumPosition
            test_html(graph, "bars.position.minimum.html")
            return nothing
        end

        # A log scale can't show zero, so the line is at the plot's edge.
        nested_test("log") do
            graph.data.values.vector = [1, 10, 100, 1000]
            graph.configuration.value_axis.scale.log_base = Log10Base
            test_html(graph, "bars.position.log.html")
            return nothing
        end
    end

    nested_test("invalid") do
        nested_test("legend") do
            graph.configuration.colors.legend.show = true
            graph.configuration.colors.palette = Dict(["Foo" => "red"])
            graph.data.colors.vector = ["Foo", "Foo", "Foo", "Foo"]
            @test_throws chomp("""
                               ArgumentError: can't specify graph.configuration.colors.legend.show
                               for a categorical graph.configuration.colors.palette
                               """) validate(ValidationContext(["graph"]), graph)
        end

        nested_test("~names") do
            graph.data.bars.names = ["Foo", "Bar"]
            @test_throws chomp("""
                               ArgumentError: invalid length of graph.data.bars.names: 2
                               is different from length of graph.data.values.vector: 4
                               """) validate(ValidationContext(["graph"]), graph)
        end

        nested_test("!mask") do
            graph.data.bars.mask = fill(false, 4)
            @test_throws "ArgumentError: all entries hidden by graph.data.bars.mask" validate(
                ValidationContext(["graph"]),
                graph,
            )
        end

        nested_test("~bar_axis") do
            graph.configuration.bar_axis.scale.percent = true
            @test_throws chomp("""
                               ArgumentError: no effect for specified graph.configuration.bar_axis.scale.percent
                               for the names of the bars
                               """) validate(ValidationContext(["graph"]), graph)
        end

        nested_test("~bar_axis_position") do
            graph.configuration.bar_axis.position = ValuePosition
            graph.configuration.bar_axis.position_value = 1
            @test_throws "ArgumentError: unsupported graph.configuration.bar_axis.position: ValuePosition" validate(
                ValidationContext(["graph"]),
                graph,
            )
        end

        nested_test("~value_axis_position") do
            graph.configuration.value_axis.position = MinimumPosition
            @test_throws chomp("""
                               ArgumentError: no effect for specified graph.configuration.value_axis.position
                               for an axis which isn't positioned
                               """) validate(ValidationContext(["graph"]), graph)
        end

        nested_test("finite") do
            nested_test("values") do
                graph.data.values.vector = Float32[0, NaN, 2, 3]
                @test_throws "ArgumentError: non-finite graph.data.values.vector[2]: NaN" validate(
                    ValidationContext(["graph"]),
                    graph,
                )
            end

            nested_test("colors") do
                graph.data.colors.vector = Float32[0, 1, Inf, 3]
                @test_throws "ArgumentError: non-finite graph.data.colors.vector[3]: Inf" validate(
                    ValidationContext(["graph"]),
                    graph,
                )
            end

            nested_test("band") do
                graph.data.value_bands.middle_offset = NaN
                @test_throws "ArgumentError: non-finite graph.configuration.value_bands.middle_offset: NaN" validate(
                    ValidationContext(["graph"]),
                    graph,
                )
            end

            nested_test("axis") do
                graph.configuration.value_axis.scale.minimum = -Inf
                @test_throws "ArgumentError: non-finite graph.configuration.value_axis.scale.minimum: -Inf" validate(
                    ValidationContext(["graph"]),
                    graph,
                )
            end
        end
    end

    nested_test("svg") do
        test_svg(graph, "bars.svg")
        return nothing
    end

    nested_test("fields") do
        fields = values_axis_vector_fields(graph)
        @test fields.data.values === graph.data.values
        @test fields.data.entities === graph.data.bars
        @test fields.configuration.axis === graph.configuration.value_axis

        fields = colors_vector_fields(graph)
        @test fields.data.values === graph.data.colors
        @test fields.data.entities === graph.data.bars
        @test fields.configuration.scale === graph.configuration.colors.scale
        @test fields.configuration.colors === graph.configuration.colors

        annotation = AnnotationData(; values = VectorValuesData(; vector = [1, 0.5, 0, 1], title = "score"))
        @test add_annotation!(graph, annotation) == 1
        @test graph.data.annotations[1] === annotation
        fields = annotations_colors_vector_fields(graph; index = 1)
        @test fields.data.values === annotation.values
        @test fields.data.entities === graph.data.bars
        @test fields.configuration.colors === annotation.colors

        @test add_annotation!(graph) == 2
        fields = annotations_colors_vector_fields(graph; index = 2)
        fields.data.values.vector = [0, 1, 0, 1]
        @test graph.data.annotations[2].values.vector == [0, 1, 0, 1]
        return nothing
    end

    nested_test("mask") do
        graph.data.bars.names = ["Foo", "Bar", "Baz", "Vaz"]
        graph.data.annotations =
            [AnnotationData(; values = VectorValuesData(; vector = [1, 0.5, 0, 1], title = "score"))]

        nested_test("()") do
            graph.data.bars.mask = [true, false, true, true]
            test_html(graph, "bars.mask.html")
            return nothing
        end

        nested_test("!hidden") do
            graph.data.bars.mask = [true, true, false, false]
            graph.data.colors.vector = [0, 1, 2, 3]
            graph.configuration.value_axis.scale.include_hidden = false
            graph.configuration.colors.scale.include_hidden = false
            graph.data.annotations[1].colors.scale.include_hidden = false
            test_html(graph, "bars.mask.!hidden.html")
            return nothing
        end
    end

    # The order lays the bars out along the bar axis; it describes all the bars, hidden ones included.
    nested_test("order") do
        graph.data.bars.order = [4, 3, 2, 1]

        nested_test("()") do
            test_html(graph, "bars.order.html")
            return nothing
        end

        nested_test("mask") do
            graph.data.bars.names = ["Foo", "Bar", "Baz", "Vaz"]
            graph.data.bars.mask = [true, false, true, true]
            graph.data.colors.vector = [0, 1, 2, 3]
            graph.data.annotations =
                [AnnotationData(; values = VectorValuesData(; vector = [1, 0.5, 0, 1], title = "score"))]
            test_html(graph, "bars.order.mask.html")
            return nothing
        end
    end

    for (orientation_name, orientation_value) in (("vertical", VerticalValues), ("horizontal", HorizontalValues))
        nested_test(orientation_name) do
            graph.configuration.values_orientation = orientation_value

            nested_test("()") do
                test_html(graph, "bars.$(orientation_name).html")
                return nothing
            end

            nested_test("names") do
                graph.data.bars.names = ["Foo", "Bar", "Baz", "Vaz"]

                nested_test("()") do
                    test_html(graph, "bars.$(orientation_name).names.html")
                    return nothing
                end

                nested_test("title") do
                    graph.configuration.bar_axis.title = "Bars"
                    test_html(graph, "bars.$(orientation_name).names.title.html")
                    return nothing
                end

                nested_test("fonts") do
                    graph.configuration.bar_axis.title = "Bars"
                    graph.configuration.bar_axis.ticks_font.size = 20
                    graph.configuration.bar_axis.title_font.size = 24
                    test_html(graph, "bars.$(orientation_name).names.fonts.html")
                    return nothing
                end

                # The margins hold every line of the axes' titles.
                nested_test("lines") do
                    graph.configuration.bar_axis.title = "Bars<br>Axis<br>Title"
                    graph.data.values.title = "Values<br>Title"
                    test_html(graph, "bars.$(orientation_name).names.lines.html")
                    return nothing
                end
            end

            nested_test("hovers") do
                graph.data.bars.names = ["Foo", "Bar", "Baz", "Vaz"]
                graph.data.bars.hover_lines = [["H: $(index)" for index in 1:4]]
                test_html(graph, "bars.$(orientation_name).hovers.html")
                return nothing
            end

            nested_test("colors") do
                nested_test("named") do
                    graph.data.colors.vector = ["red", "green", "blue", "black"]
                    test_html(graph, "bars.$(orientation_name).colors.named.html")
                    return nothing
                end

                nested_test("continuous") do
                    graph.data.colors.vector = [0, 1, 2, 3]

                    nested_test("()") do
                        test_html(graph, "bars.$(orientation_name).colors.continuous.html")
                        return nothing
                    end

                    nested_test("legend") do
                        graph.configuration.colors.legend.show = true
                        graph.data.colors.title = "Colors"
                        test_html(graph, "bars.$(orientation_name).colors.continuous.legend.html")
                        return nothing
                    end

                    nested_test("log") do
                        for (log_name, log_base) in (("log10", Log10Base), ("log2", Log2Base))
                            nested_test(log_name) do
                                graph.configuration.colors.scale.log_base = log_base
                                graph.configuration.colors.legend.show = true
                                graph.data.colors.title = "Colors"

                                nested_test("()") do
                                    graph.configuration.colors.scale.log_regularization = 1
                                    test_html(
                                        graph,
                                        "bars.$(orientation_name).colors.continuous.$(log_name).legend.html",
                                    )
                                    return nothing
                                end

                                # The labels get a % suffix, except for the small digits between the powers of 10.
                                nested_test("percent") do
                                    graph.data.colors.vector = [0.001, 0.005, 0.01, 0.02]
                                    graph.configuration.colors.scale.percent = true
                                    test_html(
                                        graph,
                                        "bars.$(orientation_name).colors.continuous.$(log_name).percent.legend.html",
                                    )
                                    return nothing
                                end
                            end
                        end
                    end
                end

                nested_test("categorical") do
                    graph.data.colors.vector = ["Foo", "Bar", "Baz", "Bar"]
                    graph.configuration.colors.palette = Dict(["Foo" => "red", "Bar" => "green", "Baz" => "blue"])

                    test_html(graph, "bars.$(orientation_name).colors.categorical.html")
                    return nothing
                end

                # The bar of the empty value is drawn in the empty color.
                nested_test("automatic") do
                    graph.data.colors.vector = ["Foo", "", "Baz", "Bar"]
                    graph.configuration.colors.palette = AutomaticColors()
                    test_html(graph, "bars.$(orientation_name).colors.automatic.empty.html")
                    return nothing
                end
            end

            nested_test("!gap") do
                graph.configuration.bars.gap = 0
                test_html(graph, "bars.$(orientation_name).!gap.html")
                return nothing
            end

            # The gap is in pixels: a fraction of each position of the bars, whose number divides the bar axis.
            nested_test("gap") do
                graph.configuration.bars.gap = 10
                n_bars = length(graph.data.values.vector)
                plot = graph.sizes.plot
                bar_axis_length = orientation_name == "vertical" ? plot.width : plot.height
                @test isapprox(graph.fig.layout[:bargap] * bar_axis_length / n_bars, 10)
                return nothing
            end

            # The gaps are part of the data area, which grows to hold them.
            nested_test("wide_gap") do
                graph.configuration.bars.gap = 300
                n_bars = length(graph.data.values.vector)
                data = graph.sizes.data
                minimal = graph.configuration.figure.minimal_net_data_size
                if orientation_name == "vertical"
                    @test data.width >= n_bars * 300 + minimal.width
                else
                    @test data.height >= n_bars * 300 + minimal.height
                end
                return nothing
            end

            nested_test("value_lines") do
                graph.configuration.value_bands.low.offset = 0.5
                graph.data.value_bands.middle_offset = 1
                graph.configuration.value_bands.high.offset = 1.5

                @assert !graph.configuration.value_bands.low.line.is_filled
                @assert !graph.configuration.value_bands.middle.line.is_filled
                @assert !graph.configuration.value_bands.high.line.is_filled

                test_html(graph, "bars.$(orientation_name).value_lines.html")
                return nothing
            end

            nested_test("value_fills") do
                graph.configuration.value_bands.low.offset = 0.5
                graph.data.value_bands.middle_offset = 1
                graph.configuration.value_bands.high.offset = 1.5

                graph.configuration.value_bands.low.line.is_filled = true
                graph.configuration.value_bands.middle.line.is_filled = true
                graph.configuration.value_bands.high.line.is_filled = true

                graph.configuration.value_bands.low.line.style = DashDotLine
                graph.configuration.value_bands.middle.line.style = SolidLine
                graph.configuration.value_bands.high.line.style = DotLine

                graph.configuration.value_bands.low.line.color = "green"
                graph.configuration.value_bands.middle.line.color = "red"
                graph.configuration.value_bands.high.line.color = "blue"

                test_html(graph, "bars.$(orientation_name).value_fills.html")
                return nothing
            end

            nested_test("log") do
                for (log_name, log_base) in (("log10", Log10Base), ("log2", Log2Base))
                    nested_test(log_name) do
                        # A value below 1, to show the bars grow from the bottom of the axis.
                        graph.data.values.vector = [0.5, 3, 40, 700]
                        graph.configuration.value_axis.scale.log_base = log_base

                        nested_test("()") do
                            test_html(graph, "bars.$(orientation_name).$(log_name).html")
                            return nothing
                        end

                        nested_test("value_fills") do
                            graph.configuration.value_bands.low.offset = 2
                            graph.data.value_bands.middle_offset = 20
                            graph.configuration.value_bands.high.offset = 200

                            graph.configuration.value_bands.low.line.is_filled = true
                            graph.configuration.value_bands.middle.line.is_filled = true
                            graph.configuration.value_bands.high.line.is_filled = true

                            graph.configuration.value_bands.low.line.color = "green"
                            graph.configuration.value_bands.middle.line.color = "red"
                            graph.configuration.value_bands.high.line.color = "blue"

                            test_html(graph, "bars.$(orientation_name).$(log_name).value_fills.html")
                            return nothing
                        end
                    end
                end
            end

            nested_test("annotations") do
                nested_test("continuous") do
                    graph.data.annotations =
                        [AnnotationData(; values = VectorValuesData(; vector = [1, 0.5, 0, 1], title = "score"))]

                    nested_test("()") do
                        test_html(graph, "bars.$(orientation_name).continuous.html")
                        return nothing
                    end

                    nested_test("legend") do
                        graph.data.annotations[1].colors.legend.show = true
                        test_html(graph, "bars.$(orientation_name).continuous.legend.html")
                        return nothing
                    end

                    # The value bands are on the value axis, not on the axis of the annotation.
                    nested_test("value_fills") do
                        graph.configuration.value_bands.low.offset = 0.5
                        graph.data.value_bands.middle_offset = 1
                        graph.configuration.value_bands.high.offset = 1.5

                        graph.configuration.value_bands.low.line.is_filled = true
                        graph.configuration.value_bands.middle.line.is_filled = true
                        graph.configuration.value_bands.high.line.is_filled = true

                        test_html(graph, "bars.$(orientation_name).continuous.value_fills.html")
                        return nothing
                    end

                    # Two annotations with the same range are colored on the same scale, whatever the ranges of their
                    # values.
                    nested_test("range") do
                        push!(
                            graph.data.annotations,
                            AnnotationData(;
                                values = VectorValuesData(; vector = [0.5, 0.6, 0.7, 0.5], title = "other score"),
                            ),
                        )
                        for annotation in graph.data.annotations
                            annotation.colors.scale.minimum = 0.25
                            annotation.colors.scale.maximum = 0.75
                        end
                        test_html(graph, "bars.$(orientation_name).continuous.range.html")
                        return nothing
                    end

                    # The annotation, and its extra gap from the tick labels, are beside the data area: left of it if
                    # the values are horizontal, else below it.
                    nested_test("sizes") do
                        sizes = graph.sizes
                        annotation_pixels =
                            graph.configuration.annotations.size +
                            graph.configuration.annotations.gap +
                            SomeGraphs.Bars.annotations_extra_gap(some_graphs_graph(graph))
                        if graph.configuration.values_orientation == HorizontalValues
                            @test (sizes.data.left, sizes.data.width) ==
                                  (sizes.plot.left + annotation_pixels, sizes.plot.width - annotation_pixels)
                            @test (sizes.data.top, sizes.data.height) == (sizes.plot.top, sizes.plot.height)
                        else
                            @test (sizes.data.left, sizes.data.width) == (sizes.plot.left, sizes.plot.width)
                            @test (sizes.data.top, sizes.data.height) ==
                                  (sizes.plot.top, sizes.plot.height - annotation_pixels)
                        end
                        return nothing
                    end

                    # The browser script keeps the annotation exact when the plot is drawn at another size.
                    nested_test("pixels") do
                        mismatches, n_patches =
                            pixels_mismatches(graph; from_size = PixelSize(700, 450), to_size = PixelSize(1300, 900))
                        @test mismatches == []
                        @test n_patches > 0
                        return nothing
                    end

                    # Only the axes of the bars can be zoomed or panned. The axis of the annotation's own length only
                    # lays out the annotation.
                    nested_test("fixed") do
                        figure = JSON.parse(graph.json)
                        function is_fixed(trace::AbstractDict, letter::AbstractString)::Bool
                            reference = get(trace, "$(letter)axis", letter)
                            axis = figure["layout"][letter * "axis" * reference[2:end]]
                            return get(axis, "fixedrange", false) === true
                        end
                        bars_trace, annotation_trace = figure["data"]
                        @test !is_fixed(bars_trace, "x") && !is_fixed(bars_trace, "y")
                        @test is_fixed(annotation_trace, "x") != is_fixed(annotation_trace, "y")
                        return nothing
                    end

                    nested_test("ticks_angle") do
                        graph.configuration.value_axis.ticks_angle = 45
                        test_html(graph, "bars.$(orientation_name).continuous.ticks_angle.html")
                        return nothing
                    end

                    # At a negative angle, the annotation's title and the tick labels slant the other way.
                    nested_test("negative_ticks_angle") do
                        graph.configuration.value_axis.ticks_angle = -45
                        test_html(graph, "bars.$(orientation_name).continuous.negative_ticks_angle.html")
                        return nothing
                    end

                    # The annotation's title keeps its own font, whatever the size of the tick labels it lines up with.
                    nested_test("ticks_font_size") do
                        graph.configuration.value_axis.ticks_font.size = 20
                        test_html(graph, "bars.$(orientation_name).continuous.ticks_font_size.html")
                        return nothing
                    end

                    nested_test("annotations_font") do
                        graph.configuration.annotations_font = FontConfiguration(; size = 20, is_italic = true)
                        test_html(graph, "bars.$(orientation_name).continuous.annotations_font.html")
                        return nothing
                    end

                    # The title falls back to the one in the colors, so this is the same graph as above.
                    nested_test("colors_title") do
                        graph.data.annotations[1].values.title = nothing
                        graph.data.annotations[1].colors.title = "score"
                        graph.data.annotations[1].colors.legend.show = true
                        test_html(graph, "bars.$(orientation_name).continuous.colors_title.html")
                        return nothing
                    end
                end

                nested_test("categorical") do
                    graph.data.annotations = [
                        AnnotationData(;
                            values = VectorValuesData(; vector = ["yes", "maybe", "no", "yes"], title = "is"),
                            colors = ColorsConfiguration(;
                                palette = Dict("yes" => "black", "maybe" => "darkgray", "no" => "lightgray"),
                            ),
                        ),
                    ]

                    nested_test("()") do
                        test_html(graph, "bars.$(orientation_name).categorical.html")
                        return nothing
                    end

                    nested_test("legend") do
                        graph.data.annotations[1].colors.legend.show = true
                        test_html(graph, "bars.$(orientation_name).categorical.legend.html")
                        return nothing
                    end

                    # The legend lists only the categories of the shown bars.
                    nested_test("shown") do
                        graph.data.annotations[1].colors.palette =
                            Dict("yes" => "black", "never" => "red", "maybe" => "darkgray", "no" => "lightgray")
                        graph.data.annotations[1].colors.legend.show = true

                        # A category of the palette which no bar has isn't listed.
                        nested_test("absent") do
                            @test sort(legend_entries_names(graph)) == ["maybe", "no", "yes"]
                            test_html(graph, "bars.$(orientation_name).categorical.shown.absent.html")
                            return nothing
                        end

                        # A category which only hidden bars have isn't listed either.
                        nested_test("hidden") do
                            graph.data.bars.mask = [true, false, true, true]
                            @test sort(legend_entries_names(graph)) == ["no", "yes"]
                            test_html(graph, "bars.$(orientation_name).categorical.shown.hidden.html")
                            return nothing
                        end
                    end
                end

                nested_test("both") do
                    graph.data.annotations = [
                        AnnotationData(; values = VectorValuesData(; vector = [1, 0.5, 0, 1], title = "score")),
                        AnnotationData(;
                            values = VectorValuesData(; vector = ["yes", "maybe", "no", "yes"], title = "is"),
                            colors = ColorsConfiguration(;
                                palette = Dict("yes" => "black", "maybe" => "darkgray", "no" => "lightgray"),
                            ),
                        ),
                    ]
                    graph.data.bars.names = ["Foo", "Bar", "Baz", "Vaz"]

                    nested_test("()") do
                        test_html(graph, "bars.$(orientation_name).both.html")
                        return nothing
                    end

                    nested_test("order") do
                        graph.data.annotations_order = [2, 1]
                        test_html(graph, "bars.$(orientation_name).both.order.html")
                        return nothing
                    end

                    nested_test("is_shown") do
                        graph.data.annotations[1].is_shown = false
                        test_html(graph, "bars.$(orientation_name).both.is_shown.html")
                        return nothing
                    end

                    # The data is moved away from the annotations far enough for the long title of the first one, which
                    # runs along the value axis, to clear the tick labels. Along a vertical axis this annotation is next
                    # to the data, and along a horizontal one it is the farthest from it.
                    nested_test("long_title") do
                        graph.configuration.value_axis.ticks_angle = 0
                        graph.data.annotations[1].values.title = "a much longer score"
                        test_html(graph, "bars.$(orientation_name).both.long_title.html")
                        return nothing
                    end
                end
            end
        end
    end
end

nested_test("series_bars") do
    foos = collect(0:10) .* 5
    bars = collect(0:10) .^ 2
    graph = series_bars_graph(;
        series = [
            SeriesData(; values = VectorValuesData(; vector = foos)),
            SeriesData(; values = VectorValuesData(; vector = bars)),
        ],
    )

    nested_test("entities") do
        @test bars_entities(graph) === graph.data.bars
    end

    nested_test("nothing") do
        graph.data.series[1].name = "Foo"
        graph.data.series[2].color = "red"
        graph.data.series[1].hover = "Foo"
        test_html(graph, "series_bars.nothing.html")
        return nothing
    end

    nested_test("fields") do
        fields = series_part_fields(graph; index = 2).values
        @test fields.data.values === graph.data.series[2].values
        @test fields.data.entities === graph.data.series[2].bars
        @test fields.configuration.axis === graph.configuration.value_axis

        annotation = AnnotationData(;
            values = VectorValuesData(; vector = [1, 0.5, 0, 0.5, 1, 0.5, 0, 0.5, 1, 0.5, 0], title = "score"),
        )
        @test add_annotation!(graph, annotation) == 1
        @test graph.data.annotations[1] === annotation
        fields = annotations_colors_vector_fields(graph; index = 1)
        @test fields.data.values === annotation.values
        @test fields.data.entities === graph.data.bars
        @test fields.configuration.colors === annotation.colors

        @test add_annotation!(graph) == 2
        fields = annotations_colors_vector_fields(graph; index = 2)
        fields.data.values.vector = collect(0:10)
        @test graph.data.annotations[2].values.vector == collect(0:10)

        series = SeriesData(; name = "Baz")
        part = add_series!(graph, series)
        @test part.index == 3
        @test part.data === series
        @test graph.data.series[3] === series
        fields = part.values
        @test fields.data.values === series.values
        @test fields.data.entities === series.bars

        part = add_series!(graph)
        @test part.index == 4
        part.data.values.vector = collect(0:10)
        @test graph.data.series[4].values.vector == collect(0:10)

        part = series_part_fields(graph; index = 2)
        @test part.graph === graph
        @test part.data === graph.data.series[2]
        @test part.index == 2

        # A series of bars calls its entities `bars`, and the view offers them as `entities` all the same.
        @test part.entities === graph.data.series[2].bars
        @test part.bars === graph.data.series[2].bars

        @test part.values.data.values === graph.data.series[2].values
        @test part.values.data.entities === graph.data.series[2].bars
        @test part.values.configuration.axis === graph.configuration.value_axis

        part.name = "Foo"
        part.is_shown = false
        @test graph.data.series[2].name == "Foo"
        @test !graph.data.series[2].is_shown
        return nothing
    end

    nested_test("mask") do
        graph.data.bars.names = "Foo-" .* string.(collect(0:10))
        graph.data.annotations = [
            AnnotationData(;
                values = VectorValuesData(; vector = [1, 0.5, 0, 0.5, 1, 0.5, 0, 0.5, 1, 0.5, 0], title = "score"),
            ),
        ]

        nested_test("bars") do
            graph.data.bars.mask = [true, false, true, true, false, true, true, false, true, true, false]
            test_html(graph, "series_bars.mask.bars.html")
            return nothing
        end

        nested_test("series") do
            graph.data.series[2].bars.mask = [true, false, true, true, false, true, true, false, true, true, false]
            test_html(graph, "series_bars.mask.series.html")
            return nothing
        end

        nested_test("both") do
            graph.data.bars.mask = [true, true, true, true, true, true, true, true, false, false, false]
            graph.data.series[2].bars.mask = [true, false, true, true, false, true, true, false, true, true, false]
            test_html(graph, "series_bars.mask.both.html")
            return nothing
        end

        nested_test("!hidden") do
            graph.data.bars.mask = [true, true, true, true, true, true, true, true, false, false, false]
            graph.configuration.value_axis.scale.include_hidden = false
            test_html(graph, "series_bars.mask.!hidden.html")
            return nothing
        end
    end

    # The shared order lays the bars of every series out along the bar axis. The bars of a series line up with the
    # shared bars, so they may not be given an order of their own.
    nested_test("order") do
        nested_test("bars") do
            graph.data.bars.order = reverse(collect(1:11))
            graph.data.bars.names = "Foo-" .* string.(collect(0:10))
            graph.data.bars.mask = [true, true, true, true, true, true, true, true, false, false, false]
            graph.data.series[2].bars.mask = [true, false, true, true, false, true, true, false, true, true, false]
            graph.data.annotations = [
                AnnotationData(;
                    values = VectorValuesData(; vector = [1, 0.5, 0, 0.5, 1, 0.5, 0, 0.5, 1, 0.5, 0], title = "score"),
                ),
            ]
            test_html(graph, "series_bars.order.bars.html")
            return nothing
        end

        nested_test("series") do
            graph.data.series[2].bars.order = reverse(collect(1:11))
            @test_throws "no effect for specified graph.data.series[2].bars.order" validate(
                ValidationContext(["graph"]),
                graph,
            )
        end
    end

    nested_test("arrangement") do
        graph.data.series[1].name = "Foo"
        graph.data.series[2].name = "Bar"

        nested_test("order") do
            graph.data.order = [2, 1]
            test_html(graph, "series_bars.order.html")
            return nothing
        end

        nested_test("is_shown") do
            graph.data.series[1].is_shown = false
            test_html(graph, "series_bars.is_shown.html")
            return nothing
        end

        nested_test("stacked") do
            graph.configuration.stacking = StackValues

            nested_test("order") do
                graph.data.order = [2, 1]
                test_html(graph, "series_bars.stacked.order.html")
                return nothing
            end

            nested_test("is_shown") do
                graph.data.series[1].is_shown = false
                test_html(graph, "series_bars.stacked.is_shown.html")
                return nothing
            end

            # Plotly shows the legend of stacked bars in reverse order, so the first column holds the last series.
            nested_test("legend_columns") do
                for index in 3:12
                    push!(graph.data.series, SeriesData(; values = VectorValuesData(; vector = collect(0:10) .+ index)))
                end
                for (index, series) in enumerate(graph.data.series)
                    series.name = "Series $(index)"
                end
                graph.configuration.figure.size.height = 250
                test_html(graph, "series_bars.stacked.legend_columns.html")
                return nothing
            end
        end
    end

    nested_test("invalid") do
        nested_test("~bar_axis_position") do
            graph.configuration.bar_axis.position = ValuePosition
            graph.configuration.bar_axis.position_value = 1
            @test_throws "ArgumentError: unsupported graph.configuration.bar_axis.position: ValuePosition" validate(
                ValidationContext(["graph"]),
                graph,
            )
        end

        nested_test("~value_axis_position") do
            graph.configuration.value_axis.position = MinimumPosition
            @test_throws chomp("""
                               ArgumentError: no effect for specified graph.configuration.value_axis.position
                               for an axis which isn't positioned
                               """) validate(ValidationContext(["graph"]), graph)
        end

        nested_test("!values") do
            graph.data.series[1].values.vector = Float32[]
            @test_throws "ArgumentError: empty vector graph.data.series[1].values.vector" validate(
                ValidationContext(["graph"]),
                graph,
            )
        end

        nested_test("~values") do
            graph.data.series[2].values.vector = [1, 2, 3]
            @test_throws chomp("""
                               ArgumentError: invalid length of graph.data.series[2].values.vector: 3
                               is different from length of graph.data.series[1].values.vector: 11
                               """) validate(ValidationContext(["graph"]), graph)
        end

        nested_test("~titles") do
            graph.data.series[1].values.title = "Foo"
            graph.data.series[2].values.title = "Bar"
            @test_throws chomp("""
                               ArgumentError: conflicting graph.data.series[2].values.title: Bar
                               is different from graph.data.series[1].values.title: Foo
                               """) validate(ValidationContext(["graph"]), graph)
        end

        nested_test("~color") do
            graph.data.series[2].color = "Oobleck"
            @test_throws "ArgumentError: invalid graph.data.series[2].color: Oobleck" validate(
                ValidationContext(["graph"]),
                graph,
            )
        end

        nested_test("stacked_mask") do
            graph.configuration.stacking = StackValues
            graph.data.series[2].bars.mask = fill(true, 11)
            @test_throws chomp("""
                               ArgumentError: can't specify both graph.data.series[2].bars.mask
                               and graph.configuration.stacking
                               """) validate(ValidationContext(["graph"]), graph)
        end

        nested_test("separate") do
            graph.configuration.stacking = StackValues
            graph.configuration.sub_graphs.separate = true
            @test_throws chomp("""
                               ArgumentError: can't specify both graph.configuration.stacking
                               and graph.configuration.sub_graphs.separate
                               """) validate(ValidationContext(["graph"]), graph)
        end

        nested_test("gap") do
            graph.configuration.sub_graphs.gap = 20
            message =
                "can't specify graph.configuration.sub_graphs.gap " * "w/o graph.configuration.sub_graphs.separate"
            @test_throws message validate(ValidationContext(["graph"]), graph)
        end

        nested_test("minimal_size") do
            graph.configuration.sub_graphs.minimal_size = 20
            message =
                "can't specify graph.configuration.sub_graphs.minimal_size " *
                "w/o graph.configuration.sub_graphs.separate"
            @test_throws message validate(ValidationContext(["graph"]), graph)
        end

        nested_test("~gap") do
            graph.configuration.sub_graphs.separate = true
            graph.configuration.sub_graphs.gap = -1
            @test_throws "ArgumentError: too low graph.configuration.sub_graphs.gap: -1" validate(
                ValidationContext(["graph"]),
                graph,
            )
        end

        nested_test("~minimal_size") do
            graph.configuration.sub_graphs.separate = true
            graph.configuration.sub_graphs.minimal_size = -1
            @test_throws "ArgumentError: too low graph.configuration.sub_graphs.minimal_size: -1" validate(
                ValidationContext(["graph"]),
                graph,
            )
        end

        nested_test("log") do
            graph.configuration.stacking = StackValues
            graph.configuration.value_axis.scale.log_base = Log10Base
            graph.configuration.value_axis.scale.log_regularization = 1
            message =
                "can't specify both " * "graph.configuration.stacking and graph.configuration.value_axis.scale.log_base"
            @test_throws message validate(ValidationContext(["graph"]), graph)
        end

        nested_test("~order") do
            graph.data.order = [1]
            @test_throws chomp("""
                               ArgumentError: invalid length of graph.data.order: 1
                               is different from length of graph.data.series: 2
                               """) validate(ValidationContext(["graph"]), graph)
        end

        nested_test("!is_shown") do
            graph.data.series[1].is_shown = false
            graph.data.series[2].is_shown = false
            @test_throws "ArgumentError: no is_shown graph.data.series" validate(ValidationContext(["graph"]), graph)
        end

        nested_test("!mask") do
            nested_test("shared") do
                graph.data.bars.mask = fill(false, 11)
                @test_throws "ArgumentError: all entries hidden by graph.data.bars.mask" validate(
                    ValidationContext(["graph"]),
                    graph,
                )
            end

            nested_test("series") do
                graph.data.series[2].bars.mask = fill(false, 11)
                @test_throws "ArgumentError: all entries hidden by graph.data.series[2].bars.mask" validate(
                    ValidationContext(["graph"]),
                    graph,
                )
            end

            nested_test("combined") do
                graph.data.bars.mask = [index <= 5 for index in 1:11]
                graph.data.series[2].bars.mask = [index > 5 for index in 1:11]
                @test_throws "ArgumentError: all entries hidden by graph.data.bars.mask & series[2].bars.mask" validate(
                    ValidationContext(["graph"]),
                    graph,
                )
            end

            nested_test("hidden") do
                graph.data.series[2].bars.mask = fill(false, 11)
                graph.data.series[2].is_shown = false
                @test validate(ValidationContext(["graph"]), graph) === nothing
            end
        end

        nested_test("annotations") do
            graph.data.annotations = [
                AnnotationData(;
                    values = VectorValuesData(; vector = [1, 0.5, 0, 0.5, 1, 0.5, 0, 0.5, 1, 0.5, 0], title = "score"),
                ),
            ]

            nested_test("fixed") do
                graph.data.annotations[1].colors.fixed = "black"
                @test_throws "ArgumentError: can't specify graph.data.annotations[1].colors.fixed" validate(
                    ValidationContext(["graph"]),
                    graph,
                )
            end

            nested_test("~order") do
                graph.data.annotations_order = [1, 2]
                @test_throws chomp("""
                                   ArgumentError: invalid length of graph.data.annotations_order: 2
                                   is different from length of graph.data.annotations: 1
                                   """) validate(ValidationContext(["graph"]), graph)
            end

            # An explicit size too small for what the graph spends on annotations and gaps is an error.
            nested_test("size") do
                graph.configuration.figure.size.height = 450
                graph.configuration.sub_graphs.separate = true
                graph.configuration.sub_graphs.gap = 40
                graph.configuration.annotations.size = 360
                graph.configuration.annotations.gap = 320
                @test_throws "ArgumentError: too low graph.configuration.figure.size.height: 450" graph.fig
                @test_throws chomp("""
                                   1 annotations of 360 + 320: 680
                                   1 gaps between graphs of 40: 40
                                   """) graph.fig
            end
        end

        nested_test("values") do
            graph.configuration.stacking = StackFractions
            graph.data.series[1].values.vector[1] = -1
            @test_throws chomp("""
                               ArgumentError: too low scaled graph.data.series[1].values.vector[1]: -1.0
                               is not at least: 0
                               when using graph.configuration.stacking: StackFractions
                               """) validate(ValidationContext(["graph"]), graph)
        end

        nested_test("mirrored") do
            push!(graph.data.series, SeriesData(; values = VectorValuesData(; vector = reverse(foos))))
            graph.configuration.mirrored = true
            @test_throws chomp("""
                               ArgumentError: odd number of graph.data.series: 3
                               when using graph.configuration.mirrored
                               """) validate(ValidationContext(["graph"]), graph)
        end

        nested_test("title") do
            graph.data.series[1].values.title = "Values"
            graph.data.series[1].name = "Foo"
            graph.data.series[2].name = "Bar"
            graph.configuration.sub_graphs.separate = true
            graph.configuration.sub_graphs.gap = 4
            @test_throws chomp(
                """
                ArgumentError: can't specify both graph.data.series[*].values.title and graph.data.series[*].name
                together with graph.configuration.sub_graphs.separate
                """,
            ) validate(ValidationContext(["graph"]), graph)
        end
    end

    for (orientation_name, orientation_value) in (("vertical", VerticalValues), ("horizontal", HorizontalValues))
        nested_test(orientation_name) do
            graph.configuration.values_orientation = orientation_value

            nested_test("()") do
                test_html(graph, "series_bars.$(orientation_name).html")
                return nothing
            end

            nested_test("mirrored") do
                graph.configuration.mirrored = true
                graph.data.bars.names = "Foo-" .* string.(collect(0:10))

                nested_test("()") do
                    test_html(graph, "series_bars.$(orientation_name).mirrored.html")
                    return nothing
                end

                # The two sides are the only two sub-graphs, so the annotations are the spine between them.
                nested_test("annotations") do
                    graph.data.annotations = [
                        AnnotationData(;
                            values = VectorValuesData(;
                                vector = [1, 0.5, 0, 0.5, 1, 0.5, 0, 0.5, 1, 0.5, 0],
                                title = "score",
                            ),
                        ),
                    ]
                    test_html(graph, "series_bars.$(orientation_name).mirrored.annotations.html")
                    return nothing
                end

                # The annotations between the two sides are a gap inside the data area, which spans both sides.
                nested_test("sizes") do
                    graph.data.annotations = [
                        AnnotationData(;
                            values = VectorValuesData(;
                                vector = [1, 0.5, 0, 0.5, 1, 0.5, 0, 0.5, 1, 0.5, 0],
                                title = "score",
                            ),
                        ),
                    ]
                    sizes = graph.sizes
                    annotation_pixels = graph.configuration.annotations.size + graph.configuration.annotations.gap
                    @test some_graphs_value(sizes.data) == some_graphs_value(sizes.plot)
                    if graph.configuration.values_orientation == HorizontalValues
                        @test sizes.net_data.width == sizes.data.width - annotation_pixels
                    else
                        @test sizes.net_data.height == sizes.data.height - annotation_pixels
                    end
                    return nothing
                end

                nested_test("pairs") do
                    graph.data.series = [
                        SeriesData(; values = VectorValuesData(; vector = foos)),
                        SeriesData(; values = VectorValuesData(; vector = bars)),
                        SeriesData(; values = VectorValuesData(; vector = reverse(foos))),
                        SeriesData(; values = VectorValuesData(; vector = reverse(bars))),
                    ]

                    nested_test("()") do
                        test_html(graph, "series_bars.$(orientation_name).mirrored.pairs.html")
                        return nothing
                    end

                    # Both pairs still share the two sides, so there is still a single spine to annotate.
                    nested_test("annotations") do
                        graph.data.annotations = [
                            AnnotationData(;
                                values = VectorValuesData(;
                                    vector = [1, 0.5, 0, 0.5, 1, 0.5, 0, 0.5, 1, 0.5, 0],
                                    title = "score",
                                ),
                            ),
                        ]
                        test_html(graph, "series_bars.$(orientation_name).mirrored.pairs.annotations.html")
                        return nothing
                    end

                    nested_test("gap") do
                        graph.configuration.sub_graphs.separate = true
                        graph.configuration.sub_graphs.gap = 20

                        nested_test("()") do
                            test_html(graph, "series_bars.$(orientation_name).mirrored.pairs.gap.html")
                            return nothing
                        end

                        # Each pair has a middle of its own and the graph has none, so the annotations stay outside.
                        nested_test("annotations") do
                            graph.data.annotations = [
                                AnnotationData(;
                                    values = VectorValuesData(;
                                        vector = [1, 0.5, 0, 0.5, 1, 0.5, 0, 0.5, 1, 0.5, 0],
                                        title = "score",
                                    ),
                                ),
                            ]
                            test_html(graph, "series_bars.$(orientation_name).mirrored.pairs.gap.annotations.html")
                            return nothing
                        end

                        # The browser script keeps the gaps between the pairs and the annotations exact when the plot is
                        # drawn at another size.
                        nested_test("pixels") do
                            graph.data.annotations = [
                                AnnotationData(;
                                    values = VectorValuesData(;
                                        vector = [1, 0.5, 0, 0.5, 1, 0.5, 0, 0.5, 1, 0.5, 0],
                                        title = "score",
                                    ),
                                ),
                            ]
                            mismatches, n_patches = pixels_mismatches(
                                graph;
                                from_size = PixelSize(700, 450),
                                to_size = PixelSize(1300, 900),
                            )
                            @test mismatches == []
                            @test n_patches > 0
                            return nothing
                        end

                        # One side of the 1st pair is hidden, so that pair keeps both its axes with one side empty.
                        nested_test("is_shown") do
                            graph.data.series[2].is_shown = false
                            test_html(graph, "series_bars.$(orientation_name).mirrored.pairs.gap.is_shown.html")
                            return nothing
                        end

                        # Neither side of the 2nd pair is shown, so that pair gives up both its axes.
                        nested_test("!is_shown") do
                            graph.data.series[3].is_shown = false
                            graph.data.series[4].is_shown = false
                            test_html(graph, "series_bars.$(orientation_name).mirrored.pairs.gap.!is_shown.html")
                            return nothing
                        end

                        # The order pairs the 1st series with the 3rd and the 2nd with the 4th.
                        nested_test("order") do
                            graph.data.order = [1, 3, 2, 4]
                            test_html(graph, "series_bars.$(orientation_name).mirrored.pairs.gap.order.html")
                            return nothing
                        end
                    end

                    nested_test("stacked") do
                        graph.configuration.stacking = StackValues
                        test_html(graph, "series_bars.$(orientation_name).mirrored.pairs.stacked.html")
                        return nothing
                    end

                    nested_test("fractions") do
                        graph.configuration.stacking = StackFractions
                        test_html(graph, "series_bars.$(orientation_name).mirrored.pairs.fractions.html")
                        return nothing
                    end

                    nested_test("log") do
                        for (log_name, log_base) in (("log10", Log10Base), ("log2", Log2Base))
                            nested_test(log_name) do
                                graph.configuration.value_axis.scale.log_base = log_base
                                graph.configuration.value_axis.scale.log_regularization = 1
                                test_html(graph, "series_bars.$(orientation_name).mirrored.pairs.$(log_name).html")
                                return nothing
                            end
                        end
                    end
                end
            end

            nested_test("gap") do
                graph.configuration.sub_graphs.separate = true
                graph.configuration.sub_graphs.gap = 20

                nested_test("()") do
                    test_html(graph, "series_bars.$(orientation_name).gap.html")
                    return nothing
                end

                # Each separate sub-graph is at least its minimal size along the value axis, so the figure grows to fit
                # them, and an explicit size too small for them is an error.
                nested_test("minimal_size") do
                    graph.configuration.sub_graphs.minimal_size = 400
                    dimension = orientation_value == VerticalValues ? :height : :width
                    @test getfield(graph.sizes.net_data, dimension) >= 800
                    setfield!(graph.configuration.figure.size, dimension, 450)
                    @test_throws "ArgumentError: too low graph.configuration.figure.size.$(dimension): 450" graph.fig
                    return nothing
                end

                nested_test("names") do
                    graph.data.series[1].name = "Foo"
                    graph.data.series[2].name = "Bar"
                    test_html(graph, "series_bars.$(orientation_name).gap.names.html")
                    return nothing
                end

                nested_test("annotations") do
                    nested_test("continuous") do
                        graph.data.annotations = [
                            AnnotationData(;
                                values = VectorValuesData(;
                                    vector = [1, 0.5, 0, 0.5, 1, 0.5, 0, 0.5, 1, 0.5, 0],
                                    title = "score",
                                ),
                            ),
                        ]

                        nested_test("()") do
                            test_html(graph, "series_bars.$(orientation_name).gap.continuous.html")
                            return nothing
                        end

                        nested_test("legend") do
                            graph.data.annotations[1].colors.legend.show = true
                            test_html(graph, "series_bars.$(orientation_name).gap.continuous.legend.html")
                            return nothing
                        end
                    end

                    nested_test("categorical") do
                        graph.data.annotations = [
                            AnnotationData(;
                                values = VectorValuesData(;
                                    vector = [
                                        "yes",
                                        "maybe",
                                        "no",
                                        "maybe",
                                        "yes",
                                        "maybe",
                                        "no",
                                        "maybe",
                                        "yes",
                                        "maybe",
                                        "no",
                                    ],
                                    title = "is",
                                ),
                                colors = ColorsConfiguration(;
                                    palette = Dict("yes" => "black", "maybe" => "darkgray", "no" => "lightgray"),
                                ),
                            ),
                        ]

                        nested_test("()") do
                            test_html(graph, "series_bars.$(orientation_name).gap.categorical.html")
                            return nothing
                        end

                        nested_test("legend") do
                            graph.data.annotations[1].colors.legend.show = true
                            test_html(graph, "series_bars.$(orientation_name).gap.categorical.legend.html")
                            return nothing
                        end
                    end

                    nested_test("both") do
                        graph.data.annotations = [
                            AnnotationData(;
                                values = VectorValuesData(;
                                    vector = [1, 0.5, 0, 0.5, 1, 0.5, 0, 0.5, 1, 0.5, 0],
                                    title = "score",
                                ),
                            ),
                            AnnotationData(;
                                values = VectorValuesData(;
                                    vector = [
                                        "yes",
                                        "maybe",
                                        "no",
                                        "maybe",
                                        "yes",
                                        "maybe",
                                        "no",
                                        "maybe",
                                        "yes",
                                        "maybe",
                                        "no",
                                    ],
                                    title = "is",
                                ),
                                colors = ColorsConfiguration(;
                                    palette = Dict("yes" => "black", "maybe" => "darkgray", "no" => "lightgray"),
                                ),
                            ),
                        ]
                        graph.data.bars.names = "Foo-" .* string.(collect(0:10))
                        test_html(graph, "series_bars.$(orientation_name).gap.both.html")
                        return nothing
                    end
                end
            end

            nested_test("hovers") do
                nested_test("both") do
                    graph.data.series[1].hover = "Foo"
                    graph.data.series[2].hover = "Bar"
                    graph.data.bars.hover_lines = ["B-" .* string.(collect(0:10))]
                    test_html(graph, "series_bars.$(orientation_name).hovers.both.html")
                    return nothing
                end

                nested_test("bars") do
                    graph.data.bars.hover_lines = ["B-" .* string.(collect(0:10))]
                    test_html(graph, "series_bars.$(orientation_name).hovers.bars.html")
                    return nothing
                end

                nested_test("series") do
                    graph.data.series[1].hover = "Foo"
                    graph.data.series[2].hover = "Bar"
                    test_html(graph, "series_bars.$(orientation_name).hovers.series.html")
                    return nothing
                end

                nested_test("series_bars") do
                    graph.data.series[1].bars.hover_lines = ["F-" .* string.(collect(0:10))]
                    graph.data.series[2].bars.hover_lines = ["B-" .* string.(collect(0:10))]

                    nested_test("()") do
                        test_html(graph, "series_bars.$(orientation_name).hovers.series_bars.html")
                        return nothing
                    end

                    nested_test("bars") do
                        graph.data.bars.hover_lines = ["S-" .* string.(collect(0:10))]
                        test_html(graph, "series_bars.$(orientation_name).hovers.series_bars.bars.html")
                        return nothing
                    end

                    nested_test("series") do
                        graph.data.series[1].hover = "Foo"
                        graph.data.series[2].hover = "Bar"
                        test_html(graph, "series_bars.$(orientation_name).hovers.series_bars.series.html")
                        return nothing
                    end
                end
            end

            nested_test("annotations") do
                nested_test("continuous") do
                    graph.data.annotations = [
                        AnnotationData(;
                            values = VectorValuesData(;
                                vector = [1, 0.5, 0, 0.5, 1, 0.5, 0, 0.5, 1, 0.5, 0],
                                title = "score",
                            ),
                        ),
                    ]

                    nested_test("()") do
                        test_html(graph, "series_bars.$(orientation_name).continuous.html")
                        return nothing
                    end

                    nested_test("legend") do
                        graph.data.annotations[1].colors.legend.show = true
                        test_html(graph, "series_bars.$(orientation_name).continuous.legend.html")
                        return nothing
                    end
                end

                nested_test("categorical") do
                    graph.data.annotations = [
                        AnnotationData(;
                            values = VectorValuesData(;
                                vector = [
                                    "yes",
                                    "maybe",
                                    "no",
                                    "maybe",
                                    "yes",
                                    "maybe",
                                    "no",
                                    "maybe",
                                    "yes",
                                    "maybe",
                                    "no",
                                ],
                                title = "is",
                            ),
                            colors = ColorsConfiguration(;
                                palette = Dict("yes" => "black", "maybe" => "darkgray", "no" => "lightgray"),
                            ),
                        ),
                    ]

                    nested_test("()") do
                        test_html(graph, "series_bars.$(orientation_name).categorical.html")
                        return nothing
                    end

                    nested_test("legend") do
                        graph.data.annotations[1].colors.legend.show = true
                        test_html(graph, "series_bars.$(orientation_name).categorical.legend.html")
                        return nothing
                    end
                end

                nested_test("both") do
                    graph.data.annotations = [
                        AnnotationData(;
                            values = VectorValuesData(;
                                vector = [1, 0.5, 0, 0.5, 1, 0.5, 0, 0.5, 1, 0.5, 0],
                                title = "score",
                            ),
                        ),
                        AnnotationData(;
                            values = VectorValuesData(;
                                vector = [
                                    "yes",
                                    "maybe",
                                    "no",
                                    "maybe",
                                    "yes",
                                    "maybe",
                                    "no",
                                    "maybe",
                                    "yes",
                                    "maybe",
                                    "no",
                                ],
                                title = "is",
                            ),
                            colors = ColorsConfiguration(;
                                palette = Dict("yes" => "black", "maybe" => "darkgray", "no" => "lightgray"),
                            ),
                        ),
                    ]
                    graph.data.bars.names = "Foo-" .* string.(collect(0:10))
                    test_html(graph, "series_bars.$(orientation_name).both.html")
                    return nothing
                end
            end

            nested_test("stacking") do
                nested_test("values") do
                    nested_test("()") do
                        graph.configuration.stacking = StackValues
                        test_html(graph, "series_bars.$(orientation_name).values.html")
                        return nothing
                    end

                    nested_test("legend") do
                        graph.data.series[1].name = "Foo"
                        graph.data.series[2].name = "Bar"
                        test_html(graph, "series_bars.$(orientation_name).values.legend.html")
                        return nothing
                    end
                end

                nested_test("fractions") do
                    graph.configuration.stacking = StackFractions
                    test_html(graph, "series_bars.$(orientation_name).fractions.html")

                    # The figure doesn't change floating point values of the graph.
                    float_values = Float64.(foos)
                    graph.data.series[1].values.vector = float_values
                    graph_to_figure(graph)
                    @test float_values == Float64.(foos)
                    return nothing
                end

                nested_test("percents") do
                    graph.configuration.stacking = StackFractions
                    graph.configuration.value_axis.scale.percent = true
                    test_html(graph, "series_bars.$(orientation_name).percents.html")
                    return nothing
                end

                nested_test("annotations") do
                    graph.configuration.stacking = StackValues
                    graph.data.series[1].name = "Foo"
                    graph.data.series[2].name = "Bar"

                    nested_test("continuous") do
                        graph.data.annotations = [
                            AnnotationData(;
                                values = VectorValuesData(;
                                    vector = [1, 0.5, 0, 0.5, 1, 0.5, 0, 0.5, 1, 0.5, 0],
                                    title = "score",
                                ),
                            ),
                        ]

                        nested_test("()") do
                            test_html(graph, "series_bars.$(orientation_name).values.continuous.html")
                            return nothing
                        end

                        nested_test("legend") do
                            graph.data.annotations[1].colors.legend.show = true
                            test_html(graph, "series_bars.$(orientation_name).values.continuous.legend.html")
                            return nothing
                        end
                    end

                    nested_test("categorical") do
                        graph.data.annotations = [
                            AnnotationData(;
                                values = VectorValuesData(;
                                    vector = [
                                        "yes",
                                        "maybe",
                                        "no",
                                        "maybe",
                                        "yes",
                                        "maybe",
                                        "no",
                                        "maybe",
                                        "yes",
                                        "maybe",
                                        "no",
                                    ],
                                    title = "is",
                                ),
                                colors = ColorsConfiguration(;
                                    palette = Dict("yes" => "black", "maybe" => "darkgray", "no" => "lightgray"),
                                ),
                            ),
                        ]

                        nested_test("()") do
                            test_html(graph, "series_bars.$(orientation_name).values.categorical.html")
                            return nothing
                        end

                        nested_test("legend") do
                            graph.data.annotations[1].colors.legend.show = true
                            test_html(graph, "series_bars.$(orientation_name).values.categorical.legend.html")
                            return nothing
                        end
                    end

                    nested_test("both") do
                        graph.data.annotations = [
                            AnnotationData(;
                                values = VectorValuesData(;
                                    vector = [1, 0.5, 0, 0.5, 1, 0.5, 0, 0.5, 1, 0.5, 0],
                                    title = "score",
                                ),
                            ),
                            AnnotationData(;
                                values = VectorValuesData(;
                                    vector = [
                                        "yes",
                                        "maybe",
                                        "no",
                                        "maybe",
                                        "yes",
                                        "maybe",
                                        "no",
                                        "maybe",
                                        "yes",
                                        "maybe",
                                        "no",
                                    ],
                                    title = "is",
                                ),
                                colors = ColorsConfiguration(;
                                    palette = Dict("yes" => "black", "maybe" => "darkgray", "no" => "lightgray"),
                                ),
                            ),
                        ]
                        graph.data.bars.names = "Foo-" .* string.(collect(0:10))
                        test_html(graph, "series_bars.values.$(orientation_name).both.html")
                        return nothing
                    end
                end
            end
        end
    end
end
