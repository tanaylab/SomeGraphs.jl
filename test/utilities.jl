function test_same_values(
    actual_values::Union{AbstractVector{<:Real}, AbstractVector{<:Maybe{Real}}},
    expected_values::Union{AbstractVector{<:Real}, AbstractVector{<:Maybe{Real}}},
)::Nothing
    @test length(actual_values) == length(expected_values)
    for (index, (actual_value, expected_value)) in enumerate(zip(actual_values, expected_values))
        @test (actual_value === nothing) == (expected_value === nothing)
        if actual_value !== nothing
            tolerance = 1e-4 * max(1, abs(expected_value))
            @assert abs(actual_value - expected_value) <= tolerance "at $(index): $(actual_value) != $(expected_value)"
        end
    end
end

# A string of 3 ASCII characters held as plain bits, like the strings which Python passes (`PythonCall`'s
# `StaticString`).
struct BitsString <: AbstractString
    code_units::NTuple{3, UInt8}
end

function BitsString(text::String)::BitsString
    return BitsString(Tuple(codeunits(text)))
end

function Base.iterate(text::BitsString, index::Integer = 1)::Maybe{Tuple{Char, Int}}
    if index > 3
        return nothing
    else
        return (Char(text.code_units[index]), index + 1)
    end
end

nested_test("utilities") do
    nested_test("plotly_figure") do
        figure = plotly_figure(SomeGraphs.Utilities.scatter(; x = [1, 2]), SomeGraphs.Utilities.Layout())
        @test length(figure.data) == 1
    end

    # A tuple of nothing but `nothing` is purged, and a tuple holding a value is kept.
    nested_test("purge_nulls") do
        fields = Dict{Symbol, Any}(:purged => (nothing, nothing), :kept => (1, nothing))
        SomeGraphs.Utilities.purge_nulls!(fields)
        @test fields == Dict{Symbol, Any}(:kept => (1, nothing))
    end

    # The view's revision changes with the data and the axes, and not with how they look.
    nested_test("ui_revision") do
        function revision(graph::Graph)::String
            return graph_to_figure(graph).layout[:uirevision]
        end

        function points(; xs::AbstractVector{<:Real} = Float32[1, 2, 3], x_title::Maybe{String} = nothing)::PointsGraph
            return points_graph(;
                x = VectorTitledData(; vector = xs, title = x_title),
                y = VectorTitledData(; vector = Float32[2, 4, 6]),
            )
        end

        nested_test("points") do
            @test length(revision(points())) == 16
            @test revision(points()) == revision(points())
            @test revision(points(; xs = Float32[1, 2, 4])) != revision(points())
            @test revision(points(; x_title = "x")) != revision(points())

            percent = points()
            percent.configuration.x_axis.scale.percent = true
            @test revision(percent) != revision(points())

            palette = points()
            palette.configuration.points.colors.palette = "Viridis"
            @test revision(palette) == revision(points())
        end

        # A hover format is part of the data, so it is part of the revision.
        nested_test("hover_format") do
            function formatted(digits::Integer)::PointsGraph
                graph = points()
                put_vector_data!(
                    points_colors_vector_fields(graph),
                    Float32[0.25, 0.5, 0.75];
                    title = "C",
                    hover_format = number_format(; digits),
                )
                return graph
            end
            @test revision(formatted(1)) == revision(formatted(1))
            @test revision(formatted(1)) != revision(formatted(2))
        end

        # The revision doesn't depend on the type of the array which holds the values (e.g. a `PyArray` or a view).
        nested_test("types") do
            @test revision(points(; xs = view(Float32[0, 1, 2, 3], 2:4))) == revision(points())

            names = bars_graph(; values = VectorTitledData(; vector = Float32[1, 2]))
            names.data.bars.names = ["Foo", "Bar"]
            bits_names = bars_graph(; values = VectorTitledData(; vector = Float32[1, 2]))
            bits_names.data.bars.names = [BitsString("Foo"), BitsString("Bar")]
            @test revision(bits_names) == revision(names)
        end

        nested_test("bars") do
            graph = bars_graph(; values = VectorTitledData(; vector = Float32[1, 2, 3]))
            vertical = revision(graph)
            graph.configuration.values_orientation = HorizontalValues
            @test revision(graph) != vertical
        end

        nested_test("distribution") do
            graph = distribution_graph(;
                distribution = DistributionData(; values = VectorTitledData(; vector = Float32[1, 2, 3])),
            )
            horizontal = revision(graph)
            graph.configuration.distribution.values_orientation = VerticalValues
            @test revision(graph) != horizontal
        end

        nested_test("heatmap") do
            graph = heatmap_graph(; entries = MatrixTitledData(; matrix = Float32[1 2; 3 4]))
            @test revision(heatmap_graph(; entries = MatrixTitledData(; matrix = Float32[1 2; 3 5]))) != revision(graph)
        end
    end

    # The `uid` of a trace is of what it draws: the same role, item and part give the same `uid`, and any other gives
    # another.
    nested_test("trace_uid") do
        uid = SomeGraphs.Utilities.trace_uid("Line", 1, "baseline")
        @test occursin(r"^[0-9a-f]{16}$", uid)
        @test SomeGraphs.Utilities.trace_uid("Line", 1, "baseline") == uid
        @test allunique([
            uid,
            SomeGraphs.Utilities.trace_uid("Line", 1, nothing),
            SomeGraphs.Utilities.trace_uid("Line", 2, "baseline"),
            SomeGraphs.Utilities.trace_uid("Line", "1", "baseline"),
            SomeGraphs.Utilities.trace_uid("Line", nothing, "baseline"),
            SomeGraphs.Utilities.trace_uid("Edges", 1, "baseline"),
        ])
    end

    # A click on an entry of a data legend hides or shows its traces, and a double click shows only them. The entries of
    # any other legend are symbols, which take no clicks.
    nested_test("set_layout_legend") do
        layout = SomeGraphs.Utilities.Layout()
        SomeGraphs.Utilities.set_layout_legend!(layout, 1; title = "data", is_data_legend = true)
        SomeGraphs.Utilities.set_layout_legend!(layout, 2; title = "symbols", is_data_legend = false)
        @test layout[:legend][:itemdoubleclick] == "toggleothers"
        @test !haskey(layout[:legend], :itemclick)
        @test [layout[:legend2][key] for key in (:itemclick, :itemdoubleclick, :titleclick)] == [false, false, false]
    end

    # The margins don't grow, and Plotly is told so by a real boolean. The content beside the plot is bounded by the
    # smallest plot's area, whatever the figure's size.
    nested_test("plotly_layout") do
        graph = points_graph()
        graph.configuration.figure.size.height = 1000
        figure_configuration = graph.configuration.figure
        sides_content =
            SidesContent(some_graphs_graph(graph); plot_size = GenericSize{Float32}(; width = 680, height = 980))
        @test (sides_content.least_plot_size.width, sides_content.least_plot_size.height) == (100, 100)
        layout =
            plotly_layout(some_graphs_value(figure_configuration); sides_content, title = nothing, has_legend = false)
        @test layout[:margin][:autoexpand] === false
    end

    nested_test("axis_screen_ticks_angle") do
        @test axis_screen_ticks_angle(nothing, true) == 0
        @test axis_screen_ticks_angle(-45, false) == -45
        @test axis_screen_ticks_angle(0, true) == -90
        @test axis_screen_ticks_angle(45, true) == -45
        @test axis_screen_ticks_angle(90, true) == 0
        @test axis_screen_ticks_angle(-45, true) == 45
        @test axis_screen_ticks_angle(-90, true) == 0
    end

    nested_test("plotly_axis_value") do
        @test plotly_axis_value(some_graphs_value(ScaleConfiguration()), nothing; is_plotly_log = false) === nothing
    end

    # A log offset is a fold, which a percent scale doesn't change. A linear offset is scaled to percents.
    nested_test("scale_axis_offset") do
        scale_axis_offset = SomeGraphs.Utilities.scale_axis_offset
        @test isapprox(
            scale_axis_offset(some_graphs_value(ScaleConfiguration(; percent = true, log_base = Log10Base)), 10.0),
            1.0,
        )
        @test isapprox(scale_axis_offset(some_graphs_value(ScaleConfiguration(; log_base = Log10Base)), 10.0), 1.0)
        @test isapprox(
            scale_axis_offset(some_graphs_value(ScaleConfiguration(; percent = true, log_base = Log2Base)), 8.0),
            3.0,
        )
        @test isapprox(scale_axis_offset(some_graphs_value(ScaleConfiguration(; percent = true)), 0.25), 25.0)
        @test isapprox(scale_axis_offset(some_graphs_value(ScaleConfiguration()), 0.25), 0.25)
    end

    nested_test("scale_axis_values") do
        values = [1, nothing]

        nested_test("default") do
            @test scale_axis_values(some_graphs_value(ScaleConfiguration()), values) == [1.0, nothing]
        end

        nested_test("log10") do
            values = [1, 10, nothing]
            return test_same_values(
                scale_axis_values(some_graphs_value(ScaleConfiguration(; log_base = Log10Base)), values),
                [0.0, 1.0, nothing],
            )
        end

        nested_test("log2") do
            values = [1, 2, nothing]
            return test_same_values(
                scale_axis_values(some_graphs_value(ScaleConfiguration(; log_base = Log2Base)), values),
                [0.0, 1.0, nothing],
            )
        end

        nested_test("percent") do
            nested_test("()") do
                return test_same_values(
                    scale_axis_values(some_graphs_value(ScaleConfiguration(; percent = true)), values),
                    [100, nothing],
                )
            end

            nested_test("log10") do
                values = [1.0, sqrt(10), 10.0, nothing]
                return test_same_values(
                    scale_axis_values(some_graphs_value(ScaleConfiguration(; log_base = Log10Base)), values),
                    [0.0, 0.5, 1.0, nothing],
                )
            end

            nested_test("log2") do
                values = [1.0, sqrt(2), 2.0, nothing]
                return test_same_values(
                    scale_axis_values(some_graphs_value(ScaleConfiguration(; log_base = Log2Base)), values),
                    [0.0, 0.5, 1.0, nothing],
                )
            end
        end
    end

    nested_test("scale_size_values") do
        sizes_configuration = SizesConfiguration()

        nested_test("default") do
            test_same_values(scale_size_values(some_graphs_value(sizes_configuration), [1, 2, 3]), [6, 12, 18])
            return nothing
        end

        nested_test("smallest") do
            sizes_configuration.smallest = 2
            test_same_values(scale_size_values(some_graphs_value(sizes_configuration), [1, 2, 3]), [2, 8, 14])
            return nothing
        end

        nested_test("span") do
            sizes_configuration.span = 10
            test_same_values(scale_size_values(some_graphs_value(sizes_configuration), [1, 2, 3]), [6, 11, 16])
            return nothing
        end

        nested_test("both") do
            sizes_configuration.smallest = 2
            sizes_configuration.span = 10
            test_same_values(scale_size_values(some_graphs_value(sizes_configuration), [1, 2, 3]), [2, 7, 12])
            return nothing
        end

        nested_test("same") do
            test_same_values(scale_size_values(some_graphs_value(sizes_configuration), [1]), [6])
            return nothing
        end

        nested_test("nothing") do
            @test scale_size_values(some_graphs_value(sizes_configuration), nothing) === nothing
        end

        nested_test("log") do
            sizes_configuration.scale.log_base = Log2Base
            sizes_configuration.scale.log_regularization = 1

            nested_test("()") do
                test_same_values(scale_size_values(some_graphs_value(sizes_configuration), [0, 1, 3]), [6, 12, 18])
                return nothing
            end

            nested_test("minimum") do
                sizes_configuration.scale.minimum = 0
                test_same_values(scale_size_values(some_graphs_value(sizes_configuration), [-1, 1, 3]), [6, 12, 18])
                return nothing
            end

            nested_test("maximum") do
                sizes_configuration.scale.maximum = 3
                test_same_values(scale_size_values(some_graphs_value(sizes_configuration), [0, 1, 4]), [6, 12, 18])
                return nothing
            end

            nested_test("smallest") do
                sizes_configuration.smallest = 2
                test_same_values(scale_size_values(some_graphs_value(sizes_configuration), [0, 1, 3]), [2, 8, 14])
                return nothing
            end

            nested_test("span") do
                sizes_configuration.span = 10
                test_same_values(scale_size_values(some_graphs_value(sizes_configuration), [0, 1, 3]), [6, 11, 16])
                return nothing
            end

            nested_test("both") do
                sizes_configuration.smallest = 2
                sizes_configuration.span = 10
                test_same_values(scale_size_values(some_graphs_value(sizes_configuration), [0, 1, 3]), [2, 7, 12])
                return nothing
            end
        end
    end

    nested_test("sizes_legend_entries") do
        sizes_configuration = SizesConfiguration()

        function test_entries(values, labels, pixel_sizes)::Nothing
            entries = sizes_legend_entries(some_graphs_value(sizes_configuration), values)
            @test [entry.label for entry in entries] == labels
            test_same_values([entry.pixel_size for entry in entries], pixel_sizes)
            return nothing
        end

        nested_test("linear") do
            nested_test("()") do
                return test_entries(
                    collect(0:100),
                    ["0", "20", "40", "60", "80", "100"],
                    [6, 8.4, 10.8, 13.2, 15.6, 18],
                )
            end

            nested_test("decimals") do
                return test_entries(
                    [3.2, 4.1],
                    ["3.2", "3.4", "3.6", "3.8", "4.0"],
                    6 .+ 12 .* ([3.2, 3.4, 3.6, 3.8, 4.0] .- 3.2) ./ 0.9,
                )
            end

            # The common prefix of the values costs no decimal places.
            nested_test("prefix") do
                return test_entries(
                    [1000.12, 1000.61],
                    ["1000.2", "1000.3", "1000.4", "1000.5", "1000.6"],
                    6 .+ 12 .* ([1000.2, 1000.3, 1000.4, 1000.5, 1000.6] .- 1000.12) ./ (1000.61 - 1000.12),
                )
            end

            nested_test("negative") do
                return test_entries([-5, 5], ["-4", "-2", "0", "2", "4"], [7.2, 9.6, 12, 14.4, 16.8])
            end

            nested_test("small") do
                return test_entries(
                    [0.00001, 0.00005],
                    ["0.00001", "0.00002", "0.00003", "0.00004", "0.00005"],
                    [6, 9, 12, 15, 18],
                )
            end

            # The entries must be at least 1 pixel apart.
            nested_test("span") do
                sizes_configuration.span = 3
                return test_entries(collect(0:10), ["0", "5", "10"], [6, 7.5, 9])
            end

            nested_test("single") do
                return test_entries([3.14159], ["3.14"], [6])
            end

            nested_test("minimum") do
                sizes_configuration.scale.minimum = 20
                return test_entries(collect(0:100), ["\u2264 20", "40", "60", "80", "100"], [6, 9, 12, 15, 18])
            end

            # Nothing is below the minimum, so it is not marked as clamped.
            nested_test("!clamped") do
                sizes_configuration.scale.minimum = 0
                return test_entries(
                    collect(0:100),
                    ["0", "20", "40", "60", "80", "100"],
                    [6, 8.4, 10.8, 13.2, 15.6, 18],
                )
            end
        end

        nested_test("log10") do
            sizes_configuration.scale.log_base = Log10Base

            nested_test("decades") do
                return test_entries([1, 100], ["1", "10", "100"], [6, 12, 18])
            end

            nested_test("si") do
                return test_entries([1, 1e6], ["1", "100", "10k", "1M"], [6, 10, 14, 18])
            end

            # Only 2 decades fit, so the next finer step is used, though it has more than 6 entries.
            nested_test("finer") do
                values = [20, 50, 100, 200, 500, 1000, 2000]
                return test_entries(
                    [16, 4096],
                    ["20", "50", "100", "200", "500", "1k", "2k"],
                    6 .+ 12 .* log10.(values ./ 16) ./ log10(4096 / 16),
                )
            end

            # The next finer step would put entries less than 1 pixel apart, so the 2 decades are kept.
            nested_test("!finer") do
                sizes_configuration.span = 4
                return test_entries([16, 4096], ["100", "1k"], 6 .+ 4 .* log10.([100, 1000] ./ 16) ./ log10(4096 / 16))
            end

            nested_test("digits") do
                return test_entries([1, 5], ["1", "2", "3", "4", "5"], 6 .+ 12 .* log10.([1, 2, 3, 4, 5]) ./ log10(5))
            end

            # Within less than a decade, the steps are linear.
            nested_test("linear") do
                return test_entries(
                    [20, 30],
                    ["20", "22", "24", "26", "28", "30"],
                    6 .+ 12 .* log10.([20, 22, 24, 26, 28, 30] ./ 20) ./ log10(1.5),
                )
            end

            # The values include the regularization, as on an axis.
            nested_test("regularization") do
                sizes_configuration.scale.log_regularization = 1
                return test_entries(collect(0:100), ["1", "10", "100"], 6 .+ 12 .* log10.([1, 10, 100]) ./ log10(101))
            end

            nested_test("maximum") do
                sizes_configuration.scale.maximum = 5
                return test_entries(
                    [1, 10],
                    ["1", "2", "3", "4", "\u2265 5"],
                    6 .+ 12 .* log10.([1, 2, 3, 4, 5]) ./ log10(5),
                )
            end
        end

        nested_test("log2") do
            sizes_configuration.scale.log_base = Log2Base

            nested_test("powers") do
                return test_entries(
                    [1, 1000],
                    ["<sub>2</sub>0", "<sub>2</sub>2", "<sub>2</sub>4", "<sub>2</sub>6", "<sub>2</sub>8"],
                    6 .+ 12 .* [0, 2, 4, 6, 8] ./ log2(1000),
                )
            end

            # The steps are of the log values, so they may be fractional powers of 2.
            nested_test("fractions") do
                return test_entries(
                    [3, 5],
                    ["<sub>2</sub>1.6", "<sub>2</sub>1.8", "<sub>2</sub>2.0", "<sub>2</sub>2.2"],
                    6 .+ 12 .* ([1.6, 1.8, 2.0, 2.2] .- log2(3)) ./ (log2(5) - log2(3)),
                )
            end
        end
    end

    # The ticks of a `Log10Base` color bar follow Plotly's rule for a vertical log axis.
    nested_test("log10_plotly_ticks") do
        log10_plotly_ticks = SomeGraphs.Utilities.log10_plotly_ticks

        nested_test("single") do
            values, labels = log10_plotly_ticks(Range(; minimum = 2, maximum = 2), 9.75; font_size = 12)
            @test values == [2.0]
            @test labels == ["100"]
        end

        nested_test("powers") do
            values, labels = log10_plotly_ticks(Range(; minimum = 0, maximum = 9), 9.75; font_size = 12)
            @test values == collect(0.0:9.0)
            @test labels == ["1", "10", "100", "1k", "10k", "100k", "1M", "10M", "100M", "1G"]
        end

        nested_test("125") do
            values, labels = log10_plotly_ticks(Range(; minimum = 0, maximum = 3), 9.75; font_size = 12)
            @test isapprox(values, log10.([1, 2, 5, 10, 20, 50, 100, 200, 500, 1000]))
            small(digit) = SomeGraphs.Utilities.minor_log_tick_label(digit; font_size = 12)
            @test labels == ["1", small(2), small(5), "10", small(2), small(5), "100", small(2), small(5), "1k"]
            @test small(2) == "<span style=\"font-size:9px\">2</span>"
        end

        # The small digits are 3/4 of the labels' font size.
        nested_test("font_size") do
            _, labels = log10_plotly_ticks(Range(; minimum = 0, maximum = 3), 9.75; font_size = 20)
            @test labels[2] == "<span style=\"font-size:15px\">2</span>"
        end

        nested_test("digits") do
            values, labels = log10_plotly_ticks(Range(; minimum = 0, maximum = 1.5), 5; font_size = 12)
            @test isapprox(values, log10.([1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 20, 30]))
            small(digit) = SomeGraphs.Utilities.minor_log_tick_label(digit; font_size = 12)
            @test labels == ["1", [small(digit) for digit in 2:9]..., "10", small(2), small(3)]
        end

        nested_test("linear") do
            values, labels = log10_plotly_ticks(Range(; minimum = 0, maximum = 0.5), 9.75; font_size = 12)
            @test isapprox(values, log10.(collect(1.0:0.2:3.0)))
            @test labels == ["1.0", "1.2", "1.4", "1.6", "1.8", "2.0", "2.2", "2.4", "2.6", "2.8", "3.0"]
        end
    end

    # The parts of the side panel are packed into columns with the least waste.
    nested_test("pack_side_panel_parts") do
        SidePanelPart = SomeGraphs.Utilities.SidePanelPart
        pack_side_panel_parts = SomeGraphs.Utilities.pack_side_panel_parts
        columns_of(places) = [place.column for place in places]
        function part(; width, height, column = nothing, order = 1, is_continuation = false)
            return SidePanelPart(; width, height, column, order, is_continuation)
        end

        nested_test("empty") do
            places, width = pack_side_panel_parts(SidePanelPart[]; horizontal_gap = 10, vertical_gap = 0.05)
            @test isempty(places)
            @test width == 0
        end

        nested_test("single") do
            places, width =
                pack_side_panel_parts([part(; width = 50, height = 0.3)]; horizontal_gap = 10, vertical_gap = 0.05)
            @test columns_of(places) == [1]
            @test places[1].x_offset == 10
            @test places[1].y_top == 1
            @test width == 60
        end

        # Two parts which fit in one column waste less there.
        nested_test("shared") do
            parts = [part(; width = 60, height = 0.45), part(; width = 60, height = 0.45)]
            places, width = pack_side_panel_parts(parts; horizontal_gap = 10, vertical_gap = 0.05)
            @test columns_of(places) == [1, 1]
            @test isapprox([place.y_top for place in places], [1, 0.5])
            @test width == 70
        end

        # The parts of a column are stacked from the top by their order.
        nested_test("order") do
            parts = [part(; width = 60, height = 0.45, order = 2), part(; width = 60, height = 0.45, order = 1)]
            places, _ = pack_side_panel_parts(parts; horizontal_gap = 10, vertical_gap = 0.05)
            @test columns_of(places) == [1, 1]
            @test isapprox([place.y_top for place in places], [0.5, 1])
        end

        # The columns without pins are ordered by the smallest order of their parts.
        nested_test("columns_order") do
            parts = [part(; width = 60, height = 0.5, order = 2), part(; width = 40, height = 0.5, order = 1)]
            places, width = pack_side_panel_parts(parts; horizontal_gap = 10, vertical_gap = 0.05)
            @test columns_of(places) == [2, 1]
            @test [place.x_offset for place in places] == [60, 10]
            @test width == 120
        end

        # Parts which don't fit in one column are in two.
        nested_test("separate") do
            parts = [part(; width = 60, height = 0.5), part(; width = 40, height = 0.5)]
            places, width = pack_side_panel_parts(parts; horizontal_gap = 10, vertical_gap = 0.05)
            @test columns_of(places) == [1, 2]
            @test [place.x_offset for place in places] == [10, 80]
            @test width == 120
        end

        # Of the splits with the same total waste, the most even one wins.
        nested_test("even") do
            parts = [part(; width = 10, height = 0.3) for _ in 1:4]
            places, width = pack_side_panel_parts(parts; horizontal_gap = 0, vertical_gap = 0)
            @test columns_of(places) == [1, 1, 2, 2]
            @test width == 20
        end

        # An empty column takes no space.
        nested_test("pinned") do
            parts = [part(; width = 50, height = 0.3), part(; width = 30, height = 0.3, column = 2)]
            places, width = pack_side_panel_parts(parts; horizontal_gap = 10, vertical_gap = 0.05)
            @test columns_of(places) == [2, 2]
            @test [place.x_offset for place in places] == [10, 10]
            @test width == 60
        end

        # Too many parts are packed by placing the tallest first, each in the first column with room.
        nested_test("many") do
            parts = [part(; width = 10, height = 0.3) for _ in 1:13]
            places, width = pack_side_panel_parts(parts; horizontal_gap = 0, vertical_gap = 0)
            @test columns_of(places) == [1, 1, 1, 2, 2, 2, 3, 3, 3, 4, 4, 4, 5]
            @test width == 50
        end

        # A part which continues a legend is at the top of its column, and its column comes right after the previous
        # column of the legend, even if another part of its column has a smaller order.
        nested_test("continuation") do
            parts = [
                part(; width = 50, height = 1),
                part(; width = 50, height = 0.4, is_continuation = true),
                part(; width = 50, height = 0.4, order = 0),
            ]
            places, width = pack_side_panel_parts(parts; horizontal_gap = 10, vertical_gap = 0.05)
            @test columns_of(places) == [1, 2, 2]
            @test isapprox([place.y_top for place in places], [1, 1, 0.55])
            @test width == 120
        end

        # Two parts which continue legends are never in the same column.
        nested_test("continuations") do
            parts = [
                part(; width = 50, height = 1),
                part(; width = 50, height = 0.3, is_continuation = true),
                part(; width = 50, height = 1),
                part(; width = 50, height = 0.3, is_continuation = true),
            ]
            places, width = pack_side_panel_parts(parts; horizontal_gap = 10, vertical_gap = 0.05)
            @test columns_of(places) == [1, 2, 3, 4]
            @test width == 240
        end
    end

    # A legend taller than the plot is split into columns, and only the first has the title.
    nested_test("legend_n_entries_per_column") do
        legend_n_entries_per_column = SomeGraphs.Utilities.legend_n_entries_per_column
        legend_configuration = some_graphs_value(LegendConfiguration())
        @test legend_n_entries_per_column(4; title = nothing, legend_configuration, plot_height = 100) == [4]
        @test legend_n_entries_per_column(10; title = "Title", legend_configuration, plot_height = 100) == [3, 4, 3]
        @test legend_n_entries_per_column(3; title = nothing, legend_configuration, plot_height = 10) == [1, 1, 1]
    end

    # The estimated sizes of legends and color bars cover the boxes Kaleido drew for them, and not by much.
    nested_test("estimators") do
        legend_pixel_width = SomeGraphs.Utilities.legend_pixel_width
        legend_pixel_height = SomeGraphs.Utilities.legend_pixel_height
        colors_scale_pixel_width = SomeGraphs.Utilities.colors_scale_pixel_width
        plotly_tick_labels = SomeGraphs.Utilities.plotly_tick_labels

        # The titles Kaleido drew for these measurements were regular, not bold.
        legend = some_graphs_value(LegendConfiguration(; show = true, title_font = FontConfiguration(; size = 14)))

        nested_test("legend_width") do
            @test 142 <=
                  legend_pixel_width(["Population of cells", "B"]; title = nothing, legend_configuration = legend) <=
                  143
        end

        nested_test("legend_title_width") do
            @test 157 <=
                  legend_pixel_width(["i"]; title = "A rather long legend title", legend_configuration = legend) <=
                  158
        end

        nested_test("legend_height") do
            @test legend_pixel_height(2; title = nothing, legend_configuration = legend) == 48
            @test legend_pixel_height(1; title = "Title", legend_configuration = legend) == 48
        end

        # Kaleido drew a legend of 24 pixels 294 pixels wide, and one of 3 entries 113 pixels tall (82 at 16 pixels).
        nested_test("legend_font_size") do
            large = some_graphs_value(LegendConfiguration(; show = true, font = FontConfiguration(; size = 24)))
            @test 294 <= legend_pixel_width(["WWWWWWWWWW"]; title = nothing, legend_configuration = large) <= 295
            @test legend_pixel_height(3; title = nothing, legend_configuration = large) == 113
            medium = some_graphs_value(LegendConfiguration(; show = true, font = FontConfiguration(; size = 16)))
            @test legend_pixel_height(3; title = nothing, legend_configuration = medium) == 82
        end

        # A bold legend is as wide as its bold entries.
        nested_test("legend_bold") do
            bold = some_graphs_value(LegendConfiguration(; show = true, font = FontConfiguration(; is_bold = true)))
            @test legend_pixel_width(["Population of cells"]; title = nothing, legend_configuration = bold) ==
                  ceil(text_size("Population of cells"; is_bold = true).width + 46)
        end

        # Kaleido drew a legend of 2 entries of 12 pixels with a title of 24 pixels 266 by 80 pixels.
        nested_test("legend_title_font_size") do
            large = some_graphs_value(LegendConfiguration(; show = true, title_font = FontConfiguration(; size = 24)))
            @test 266 <=
                  legend_pixel_width(["i", "B"]; title = "A rather long legend title", legend_configuration = large) <=
                  267
            @test legend_pixel_height(2; title = "A rather long legend title", legend_configuration = large) == 80
        end

        nested_test("colors_scale_unit") do
            labels = plotly_tick_labels(
                some_graphs_value(ScaleConfiguration()),
                Range(; minimum = 0, maximum = 1),
                9.25;
                font = some_graphs_value(FontConfiguration()),
            )
            @test labels == ["0", "0.2", "0.4", "0.6", "0.8", "1"]
            @test 47.8 <= colors_scale_pixel_width(labels; title = nothing, legend_configuration = legend) <= 50
        end

        nested_test("colors_scale_negative") do
            labels = plotly_tick_labels(
                some_graphs_value(ScaleConfiguration()),
                Range(; minimum = -3, maximum = 3),
                9.25;
                font = some_graphs_value(FontConfiguration()),
            )
            @test labels == ["\u22123", "\u22122", "\u22121", "0", "1", "2", "3"]
            @test 45 <= colors_scale_pixel_width(labels; title = nothing, legend_configuration = legend) <= 47
        end

        # Plotly shows "120k", but the estimate doesn't know it would, so it takes the wider "120000".
        nested_test("colors_scale_large") do
            labels = plotly_tick_labels(
                some_graphs_value(ScaleConfiguration()),
                Range(; minimum = 0, maximum = 123456),
                9.25;
                font = some_graphs_value(FontConfiguration()),
            )
            @test labels[end] == "120000"
            @test 58.9 <= colors_scale_pixel_width(labels; title = nothing, legend_configuration = legend) <= 75
        end

        # A `Log10Base` color bar has our own ticks, with the scale's suffix, except for the small digits between the
        # powers of 10.
        nested_test("colors_scale_log10") do
            labels = plotly_tick_labels(
                some_graphs_value(ScaleConfiguration(; log_base = Log10Base, percent = true)),
                Range(; minimum = 0, maximum = 3),
                9.75;
                font = some_graphs_value(FontConfiguration()),
            )
            small(digit) = SomeGraphs.Utilities.minor_log_tick_label(digit; font_size = 12)
            @test labels == ["1%", small(2), small(5), "10%", small(2), small(5), "100%", small(2), small(5), "1k%"]
        end

        nested_test("colors_scale_single") do
            @test plotly_tick_labels(
                some_graphs_value(ScaleConfiguration()),
                Range(; minimum = 2, maximum = 2),
                9.25;
                font = some_graphs_value(FontConfiguration()),
            ) == ["2"]
            @test plotly_tick_labels(
                some_graphs_value(ScaleConfiguration()),
                Range(; minimum = 2.5, maximum = 2.5),
                9.25;
                font = some_graphs_value(FontConfiguration()),
            ) == ["2.5"]
        end

        nested_test("colors_scale_title") do
            @test 125.2 <=
                  colors_scale_pixel_width(["1"]; title = "A long color bar title", legend_configuration = legend) <=
                  127
        end

        # Kaleido drew a color bar with a title of 24 pixels 214.67 pixels wide.
        nested_test("colors_scale_title_font_size") do
            large = some_graphs_value(LegendConfiguration(; show = true, title_font = FontConfiguration(; size = 24)))
            @test 214.67 <=
                  colors_scale_pixel_width(["1"]; title = "A long color bar title", legend_configuration = large) <=
                  217
        end

        # An axis may get any count of ticks, so its candidate labels are those of all of them, each at its position.
        nested_test("axis_ticks") do
            axis_ticks_candidates = SomeGraphs.Utilities.axis_ticks_candidates
            widest(labels; font_size = 12) = Float32(maximum(text_size(label; font_size).width for label in labels))

            nested_test("counts") do
                scaled_range = Range(; minimum = 0, maximum = 2.5)
                @test plotly_tick_labels(
                    some_graphs_value(ScaleConfiguration()),
                    scaled_range,
                    5;
                    font = some_graphs_value(FontConfiguration()),
                ) == ["0", "1", "2"]
                labels = plotly_tick_labels(
                    some_graphs_value(ScaleConfiguration()),
                    scaled_range,
                    10;
                    font = some_graphs_value(FontConfiguration()),
                )
                @test labels == ["0", "0.5", "1", "1.5", "2", "2.5"]
                widths, positions = axis_ticks_candidates(
                    some_graphs_value(ScaleConfiguration()),
                    scaled_range;
                    font = some_graphs_value(FontConfiguration()),
                )
                @test maximum(widths) == widest(labels)
                @test extrema(positions) == (0, 1)
                @test 0.8f0 in positions
            end

            nested_test("large") do
                scaled_range = Range(; minimum = 0, maximum = 123456)
                widths, _ = axis_ticks_candidates(
                    some_graphs_value(ScaleConfiguration()),
                    scaled_range;
                    font = some_graphs_value(FontConfiguration()),
                )
                @test maximum(widths) == widest(["100000", "120000"])
            end

            # Kaleido drew "10k", "10.05k", ..., "10.4k". An SI label with decimals is wider than the plain one.
            nested_test("si") do
                scaled_range = Range(; minimum = 10000, maximum = 10400)
                @test plotly_tick_labels(
                    some_graphs_value(ScaleConfiguration()),
                    scaled_range,
                    10;
                    font = some_graphs_value(FontConfiguration()),
                ) == ["10000", "10.05k", "10100", "10.15k", "10200", "10.25k", "10300", "10.35k", "10400"]
            end

            # Which form is wider depends on the face of the font: here an SI label is wider in regular, and a plain one
            # in italic.
            nested_test("si_face") do
                scaled_range = Range(; minimum = 990000, maximum = 1000000)
                @test plotly_tick_labels(
                    some_graphs_value(ScaleConfiguration()),
                    scaled_range,
                    6;
                    font = some_graphs_value(FontConfiguration()),
                ) == ["990000", "0.992M", "0.994M", "0.996M", "0.998M", "1000000"]
                @test plotly_tick_labels(
                    some_graphs_value(ScaleConfiguration()),
                    scaled_range,
                    6;
                    font = some_graphs_value(FontConfiguration(; is_italic = true)),
                ) == ["990000", "992000", "994000", "996000", "998000", "1000000"]
            end

            # Beyond 10^14, Plotly writes powers of 10. The plain labels are wider, so they are the estimate.
            nested_test("huge") do
                scaled_range = Range(; minimum = 0, maximum = 1e16)
                @test plotly_tick_labels(
                    some_graphs_value(ScaleConfiguration()),
                    scaled_range,
                    5;
                    font = some_graphs_value(FontConfiguration()),
                ) == ["0", "5000000000000000", "10000000000000000"]
            end

            nested_test("font_size") do
                scaled_range = Range(; minimum = 0, maximum = 123456)
                widths, _ = axis_ticks_candidates(
                    some_graphs_value(ScaleConfiguration()),
                    scaled_range;
                    font = some_graphs_value(FontConfiguration(; size = 20)),
                )
                @test maximum(widths) == widest(["100000", "120000"]; font_size = 20)
            end
        end

        # A label of 111 by 10 pixels, which Kaleido drew 111 by 10 at 0 (centered on its tick), 10 by 111 at 90 or
        # -90, and 83 by 81 at 45 or -45 (it ends or starts at its tick, and its ink reaches up to 3 pixels past).
        nested_test("rotated_label_extent") do
            rotated_label_extent = SomeGraphs.Utilities.rotated_label_extent
            function extent(screen_angle, is_vertical_axis)
                return rotated_label_extent(; width = 111, height = 10, screen_angle, is_vertical_axis)
            end
            slanted = (111 + 10) * sqrt(0.5)

            nested_test("x") do
                @test extent(0, false) == SomeGraphs.Utilities.LabelExtent(; depth = 10, before = 55.5, after = 55.5)
                @test extent(-90, false) == SomeGraphs.Utilities.LabelExtent(; depth = 111, before = 5, after = 5)
                rising = extent(-45, false)
                @test isapprox(rising.depth, slanted)
                @test isapprox(rising.before, slanted)
                @test rising.after == 0
                @test isapprox(extent(45, false).after, slanted)
            end

            nested_test("y") do
                @test extent(0, true) == SomeGraphs.Utilities.LabelExtent(; depth = 111, before = 5, after = 5)
                @test extent(90, true) == SomeGraphs.Utilities.LabelExtent(; depth = 10, before = 55.5, after = 55.5)
                rising = extent(-45, true)
                @test isapprox(rising.depth, slanted)
                @test rising.before == 0
                @test isapprox(rising.after, slanted)
                @test isapprox(extent(45, true).before, slanted)
            end
        end

        # An axis without ticks has no tick labels to reach past the start of its data.
        nested_test("tick_labels_reach_before_start") do
            reach = SomeGraphs.Utilities.tick_labels_reach_before_start(
                some_graphs_value(AxisConfiguration(; show_ticks = false)),
                Range(; minimum = 0, maximum = 10);
                is_vertical_axis = false,
                least_length = 100,
            )
            @test reach == 0
        end

        # Two boxes on top of each other are close while the second shifts along the diagonal step by up to the sum of
        # their halves. A second box far above the first is never close to it, since the shifts which bring it close
        # along the boxes and across them don't meet.
        nested_test("slanted_boxes_overlap_shifts") do
            slanted_boxes_overlap_shifts = SomeGraphs.Utilities.slanted_boxes_overlap_shifts
            function shifts(second_center)
                return slanted_boxes_overlap_shifts(;
                    first_center = (0, 0),
                    first_width = 10,
                    second_center,
                    second_width = 10,
                    height = 10,
                    screen_angle = 0,
                    step = (sqrt(0.5), sqrt(0.5)),
                    clearance = 0,
                )
            end
            overlap = shifts((0, 0))
            @test overlap !== nothing
            @test isapprox(overlap[1], -10 / sqrt(0.5))
            @test isapprox(overlap[2], 10 / sqrt(0.5))
            @test shifts((0, 100)) === nothing
        end

        # Each group of labels reaches its own side. A label near an end of its axis overhangs into the side next to it,
        # by its reach less its distance from that end, for a plot's area of at least 200 by 100.
        nested_test("sides_content") do
            add_labels! = SomeGraphs.Utilities.add_labels!
            sides_content = SidesContent(;
                least_plot_size = GenericSize{Float32}(; width = 200, height = 100),
                plot_size = GenericSize{Float32}(; width = 200, height = 100),
            )
            sides(content) = (; content.left, content.right, content.top, content.bottom)
            @test sides(sides_content) == (; left = 0, right = 0, top = 0, bottom = 0)

            add_labels!(
                sides_content;
                widths = [40, 40],
                positions = [0, 1],
                height = 10,
                screen_angle = 0,
                is_vertical_axis = false,
                gap = 5,
                title_height = 12,
                standoff = 10,
            )
            @test sides(sides_content) == (; left = 20, right = 20, top = 0, bottom = 5 + 10 + 10 + 12)

            add_labels!(
                sides_content;
                widths = [60],
                positions = [0.25],
                height = 10,
                screen_angle = 0,
                is_vertical_axis = false,
                gap = 5,
            )
            @test sides(sides_content) == (; left = 20, right = 20, top = 0, bottom = 37)

            add_labels!(
                sides_content;
                widths = [60],
                positions = [0.5],
                height = 10,
                screen_angle = 0,
                is_vertical_axis = true,
                gap = 1,
            )
            @test sides(sides_content) == (; left = 1 + 60, right = 20, top = 0, bottom = 37)
        end
    end

    # The sizes of texts drawn by Kaleido, with their kerning.
    nested_test("text_size") do
        nested_test("empty") do
            @test text_size("").width == 0
            @test text_size("").height == 12
        end

        nested_test("kerned") do
            @test isapprox(text_size("Population of cells").width, 96.126; atol = 0.001)
        end

        nested_test("wide") do
            @test isapprox(text_size("WWWWWWWWWW").width, 124.260; atol = 0.001)
        end

        nested_test("font_size") do
            size = text_size("A long color bar title"; font_size = 14)
            @test isapprox(size.width, 123.914; atol = 0.001)
            @test size.height == 14
        end

        nested_test("bold") do
            @test isapprox(text_size("Population of cells"; is_bold = true).width, 97.758; atol = 0.001)
        end

        nested_test("italic") do
            @test isapprox(text_size("Population of cells"; is_italic = true).width, 90.528; atol = 0.001)
        end

        nested_test("bold_italic") do
            @test isapprox(
                text_size("Population of cells"; is_bold = true, is_italic = true).width,
                92.106;
                atol = 0.001,
            )
        end

        nested_test("missing") do
            nested_test("regular") do
                @test text_size("\u4e2d").width == SomeGraphs.Utilities.LATO_REGULAR_FACE.widest_advance * 12 / 2000
            end

            nested_test("bold") do
                @test text_size("\u4e2d"; is_bold = true).width ==
                      SomeGraphs.Utilities.LATO_BOLD_FACE.widest_advance * 12 / 2000
            end
        end

        # The width is that of the widest line, and each line after the first adds Plotly's line spacing.
        nested_test("lines") do
            size = text_size("Population of cells<br>WWWWWWWWWW<BR>W")
            @test isapprox(size.width, 124.260; atol = 0.001)
            @test isapprox(size.height, 12 * (1 + 2 * 1.3); atol = 0.001)
        end

        # Plotly doesn't break a line at `<br/>`.
        nested_test("unbroken") do
            size = text_size("W<br/>W")
            @test size.width > text_size("WW").width
            @test size.height == 12
        end
    end

    nested_test("values") do
        data_context = ValidationContext(["values_data"])
        configuration_context = ValidationContext(["axis_configuration"])
        configuration = AxisConfiguration()
        configuration.scale.log_base = Log2Base

        validate_values(data_context, nothing, configuration_context, some_graphs_value(configuration))

        data = [0.0, 1.0]

        nested_test("negative") do
            @test_throws chomp(
                """
                ArgumentError: too low values_data.([1] + axis_configuration.scale.log_regularization): 0.0
                is not above: 0
                """,
            ) validate_values(data_context, data, configuration_context, some_graphs_value(configuration))
        end

        nested_test("positive") do
            configuration.scale.log_regularization = 1
            return validate_values(data_context, data, configuration_context, some_graphs_value(configuration))
        end
    end

    nested_test("colors") do
        data_context = ValidationContext(["colors_data"])
        data = nothing
        configuration_context = ValidationContext(["colors_configuration"])
        configuration = ColorsConfiguration()
        validate_colors(data_context, data, configuration_context, some_graphs_value(configuration))

        nested_test("fixed") do
            configuration.fixed = "red"
            data = [1.0, 2.0]
            @test_throws chomp("""
                               ArgumentError: can't specify colors_data
                               for colors_configuration.fixed: red
                               """) validate_colors(
                data_context,
                data,
                configuration_context,
                some_graphs_value(configuration),
            )
        end

        nested_test("legend") do
            configuration.legend.show = true

            nested_test("!data") do
                @test_throws chomp("""
                                   ArgumentError: must specify colors_data
                                   for colors_configuration.legend.show
                                   """) validate_colors(
                    data_context,
                    data,
                    configuration_context,
                    some_graphs_value(configuration),
                )
            end

            nested_test("named") do
                data = ["red", "green", "blue"]
                @test_throws chomp("""
                                   ArgumentError: can't specify colors_configuration.legend.show
                                   for named colors_data
                                   """) validate_colors(
                    data_context,
                    data,
                    configuration_context,
                    some_graphs_value(configuration),
                )
            end
        end

        nested_test("explicit") do
            data = ["red", "Oobleck"]
            @test_throws "ArgumentError: invalid colors_data[2]: Oobleck" validate_colors(
                data_context,
                data,
                configuration_context,
                some_graphs_value(configuration),
            )
        end

        nested_test("categorical") do
            nested_test("missing") do
                configuration.palette = Dict("Foo" => "red", "Bar" => "green")
                @test_throws chomp("""
                                   ArgumentError: must specify (categorical) colors_data
                                   for categorical colors_configuration.palette
                                   """) validate_colors(
                    data_context,
                    data,
                    configuration_context,
                    some_graphs_value(configuration),
                )
            end

            nested_test("palette") do
                configuration.palette = Dict("Foo" => "red", "Bar" => "green")
                data = ["Foo", "Bar", "", "Baz"]
                mask = [true, true, false, true]
                @test_throws chomp("""
                                   ArgumentError: invalid colors_data[4]: Baz
                                   does not exist in colors_configuration.palette
                                   """) validate_colors(
                    data_context,
                    data,
                    configuration_context,
                    some_graphs_value(configuration),
                    mask,
                )
            end

            nested_test("continuous") do
                configuration.palette = [0 => "red", 1 => "green"]
                data = ["Foo", "Bar", "Baz"]
                @test_throws chomp("""
                                   ArgumentError: categorical colors_data
                                   specified for continuous colors_configuration.palette
                                   """) validate_colors(
                    data_context,
                    data,
                    configuration_context,
                    some_graphs_value(configuration),
                )
            end

            nested_test("axis") do
                configuration.scale.percent = true
                data = ["Foo", "Bar"]
                @test_throws chomp("""
                                   ArgumentError: must specify numeric colors_data
                                   when using any of colors_configuration.scale.(minimum,maximum,log_base,percent)
                                   """) validate_colors(
                    data_context,
                    data,
                    configuration_context,
                    some_graphs_value(configuration),
                )
            end
        end

        nested_test("continuous") do
            nested_test("missing") do
                configuration.palette = [0 => "red", 1 => "green"]
                @test_throws chomp("""
                                   ArgumentError: must specify (numeric) colors_data
                                   for continuous colors_configuration.palette
                                   """) validate_colors(
                    data_context,
                    data,
                    configuration_context,
                    some_graphs_value(configuration),
                )
            end

            data = [0, 1]

            nested_test("()") do
                configuration.palette = [0 => "red", 1 => "green"]
                return validate_colors(data_context, data, configuration_context, some_graphs_value(configuration))
            end

            nested_test("palette") do
                configuration.palette = Dict("Foo" => "red", "Bar" => "green")
                @test_throws chomp("""
                                   ArgumentError: numeric colors_data
                                   specified for categorical colors_configuration.palette
                                   """) validate_colors(
                    data_context,
                    data,
                    configuration_context,
                    some_graphs_value(configuration),
                )
            end

            nested_test("log") do
                configuration.scale.log_base = Log2Base

                @test_throws chomp(
                    """
                    ArgumentError: too low colors_data[1].(value + colors_configuration.scale.log_regularization): 0.0
                    is not above: 0
                    """,
                ) validate_colors(data_context, data, configuration_context, some_graphs_value(configuration))

                configuration.scale.log_regularization = 1
                return validate_colors(data_context, data, configuration_context, some_graphs_value(configuration))
            end
        end
    end
end
