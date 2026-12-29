nested_test("points") do
    graph = points_graph(;
        x = VectorTitledData(; vector = collect(0:10) .* 10),
        y = VectorTitledData(; vector = collect(0:10) .^ 2),
    )

    nested_test("entities") do
        @test edges_entities(graph) === graph.data.edges.entities
    end

    nested_test("flip_graph_axes") do
        x, y = graph.data.x, graph.data.y
        flipped = flip_graph_axes(graph)
        @test flipped.data.x === y
        @test flipped.data.y === x
        @test flip_graph_axes!(graph) === graph
        @test graph.data.x === y
        @test graph.data.y === x
    end

    # Swapping X and Y mirrors the label directions across the rising diagonal, and keeps every other setting.
    nested_test("flip_labels") do
        directions = [UpDirection, DownRightDirection, nothing, AwayFromTopLeftDirection, AwayFromCenterDirection]
        flipped_directions =
            [RightDirection, UpLeftDirection, nothing, AwayFromBottomRightDirection, AwayFromCenterDirection]
        graph.data.points.label_directions = vcat(directions, fill(nothing, 6))
        graph.configuration.same_scale = true
        graph.configuration.points_title = "point"

        flipped = flip_graph_axes(graph)
        @test flipped.data.points.label_directions[1:5] == flipped_directions
        @test graph.data.points.label_directions[1:5] == directions
        @test flipped.configuration.same_scale
        @test flipped.configuration.points_title == "point"
        @test flipped.configuration.labels === graph.configuration.labels

        flip_graph_axes!(graph)
        @test graph.data.points.label_directions[1:5] == flipped_directions
    end

    # Swapping X and Y swaps the low and high diagonal bands, and negates each offset (inverts it on a log scale).
    nested_test("flip_diagonal_bands") do
        nested_test("linear") do
            graph.data.diagonal_bands.low_offset = -10
            graph.data.diagonal_bands.middle_offset = 0
            graph.data.diagonal_bands.high_offset = 20
            graph.configuration.diagonal_bands.low.offset = -5
            graph.configuration.diagonal_bands.high.offset = 8
            low_line = graph.configuration.diagonal_bands.low.line
            high_line = graph.configuration.diagonal_bands.high.line

            for flipped in (flip_graph_axes(graph), flip_graph_axes!(graph))
                @test flipped.data.diagonal_bands.low_offset == -20
                @test flipped.data.diagonal_bands.middle_offset === 0.0f0
                @test flipped.data.diagonal_bands.high_offset == 10
                @test flipped.configuration.diagonal_bands.low.offset == -8
                @test flipped.configuration.diagonal_bands.middle.offset === nothing
                @test flipped.configuration.diagonal_bands.high.offset == 5
                @test flipped.configuration.diagonal_bands.low.line === high_line
                @test flipped.configuration.diagonal_bands.high.line === low_line
            end
        end

        nested_test("log") do
            graph.configuration.x_axis.scale.log_base = Log10Base
            graph.configuration.y_axis.scale.log_base = Log10Base
            graph.data.diagonal_bands.low_offset = 0.5
            graph.data.diagonal_bands.high_offset = 4
            graph.configuration.diagonal_bands.middle.offset = 2

            flipped = flip_graph_axes(graph)
            @test flipped.data.diagonal_bands.low_offset == 0.25
            @test flipped.data.diagonal_bands.high_offset == 2
            @test flipped.configuration.diagonal_bands.middle.offset == 0.5
        end
    end

    # Points far from the falling diagonal get labels pointing away from it, as genes far from the diagonal of a
    # differential expression graph would.
    nested_test("labels") do
        graph.configuration.figure.size.width = 500
        graph.configuration.figure.size.height = 400
        graph.data.points.entities.names = ["A", "B", "C", "D", "E", "F", "G", "H", "I", "J", "K"]
        graph.data.points.label_directions = [
            AwayFromRisingDiagonalDirection,
            nothing,
            AwayFromRisingDiagonalDirection,
            nothing,
            UpDirection,
            nothing,
            nothing,
            nothing,
            DownRightDirection,
            nothing,
            AwayFromRisingDiagonalDirection,
        ]

        nested_test("()") do
            test_html(graph, "points.labels.html")
            return nothing
        end

        nested_test("categorical") do
            graph.configuration.points.colors.palette = Dict("Foo" => "red", "Bar" => "green")
            graph.data.points.colors.vector =
                ["Foo", "Bar", "Foo", "Bar", "Foo", "Bar", "Foo", "Bar", "Foo", "Bar", "Foo"]
            graph.configuration.labels.color = nothing
            graph.configuration.labels.line.color = nothing
            test_html(graph, "points.labels.categorical.html")
            return nothing
        end

        # Without a palette, Plotly colors positive values by its `Reds` scale.
        nested_test("continuous") do
            graph.data.points.colors.vector = collect(0:10)
            graph.configuration.labels.color = nothing
            test_html(graph, "points.labels.continuous.html")
            return nothing
        end

        nested_test("named") do
            graph.configuration.points.colors.palette = "Viridis"
            graph.data.points.colors.vector = collect(0:10)
            graph.configuration.labels.color = nothing
            test_html(graph, "points.labels.named.html")
            return nothing
        end

        nested_test("strings") do
            graph.data.points.colors.vector =
                ["red", "green", "blue", "green", "orange", "green", "red", "green", "purple", "green", "brown"]
            graph.configuration.labels.color = nothing
            test_html(graph, "points.labels.strings.html")
            return nothing
        end

        nested_test("any") do
            graph.data.points.label_directions = Maybe{LabelDirection}[
                direction === nothing ? nothing : AnyDirection for direction in graph.data.points.label_directions
            ]
            test_html(graph, "points.labels.any.html")
            return nothing
        end

        nested_test("boxed") do
            graph.configuration.labels.font.size = 16
            graph.configuration.labels.background_color = "lightyellow"
            graph.configuration.labels.border.style = SolidLine
            graph.configuration.labels.border.color = "black"
            test_html(graph, "points.labels.boxed.html")
            return nothing
        end

        # Bold and italic labels are placed by the widths of their Lato face.
        nested_test("styled") do
            graph.configuration.labels.font.is_bold = true
            graph.configuration.labels.font.is_italic = true
            graph.configuration.labels.border.style = SolidLine
            graph.configuration.labels.border.color = "black"
            test_html(graph, "points.labels.styled.html")
            return nothing
        end

        # Without a line, the box is shifted to where it would be with a line.
        nested_test("!line") do
            graph.configuration.labels.line.style = nothing
            test_html(graph, "points.labels.!line.html")
            return nothing
        end

        # A label hovers as its point does: the same text, on the point's color.
        nested_test("hovers") do
            graph.data.points.entities.hover_lines = [["H: $(index)" for index in 1:11]]
            graph.configuration.labels.color = nothing
            test_html(graph, "points.labels.hovers.html")
            return nothing
        end

        # With the same scale, Plotly lengthens the range of the x axis, and the labels are placed in the range it
        # shows.
        nested_test("same_scale") do
            graph.configuration.same_scale = true

            nested_test("()") do
                test_html(graph, "points.labels.same_scale.html")
                return nothing
            end

            nested_test("minimum") do
                graph.configuration.x_axis.scale.minimum = 0
                test_html(graph, "points.labels.same_scale.minimum.html")
                return nothing
            end

            nested_test("maximum") do
                graph.configuration.x_axis.scale.maximum = 100
                test_html(graph, "points.labels.same_scale.maximum.html")
                return nothing
            end

            # Without a span, no range is lengthened.
            nested_test("flat") do
                graph.data.x = VectorTitledData(; vector = fill(50, 11))
                test_html(graph, "points.labels.same_scale.flat.html")
                return nothing
            end
        end
    end

    nested_test("()") do
        test_html(graph, "points.html")
        return nothing
    end

    nested_test("!grid") do
        graph.configuration.x_axis.show_grid = false
        graph.configuration.y_axis.show_grid = false
        test_html(graph, "points.!grid.html")
        return nothing
    end

    nested_test("fields") do
        fields = x_axis_vector_fields(graph)
        @test fields.data.values === graph.data.x
        @test fields.data.entities === graph.data.points.entities
        @test fields.configuration.axis === graph.configuration.x_axis

        fields = y_axis_vector_fields(graph)
        @test fields.data.values === graph.data.y
        @test fields.data.entities === graph.data.points.entities
        @test fields.configuration.axis === graph.configuration.y_axis

        fields = points_colors_vector_fields(graph)
        @test fields.data.values === graph.data.points.colors
        @test fields.data.entities === graph.data.points.entities
        @test fields.configuration.scale === graph.configuration.points.colors.scale
        @test fields.configuration.colors === graph.configuration.points.colors

        fields = points_sizes_vector_fields(graph)
        @test fields.data.values === graph.data.points.sizes
        @test fields.data.entities === graph.data.points.entities
        @test fields.configuration.scale === graph.configuration.points.sizes.scale
        @test fields.configuration.sizes === graph.configuration.points.sizes

        fields = borders_colors_vector_fields(graph)
        @test fields.data.values === graph.data.borders.colors
        @test fields.data.entities === graph.data.points.entities
        @test fields.configuration.colors === graph.configuration.borders.colors

        fields = borders_sizes_vector_fields(graph)
        @test fields.data.values === graph.data.borders.sizes
        @test fields.data.entities === graph.data.points.entities
        @test fields.configuration.sizes === graph.configuration.borders.sizes

        fields = edges_colors_vector_fields(graph)
        @test fields.data.values === graph.data.edges.colors
        @test fields.data.entities === graph.data.edges.entities
        @test fields.configuration.colors === graph.configuration.edges.colors

        fields = edges_sizes_vector_fields(graph)
        @test fields.data.values === graph.data.edges.sizes
        @test fields.data.entities === graph.data.edges.entities
        @test fields.configuration.sizes === graph.configuration.edges.sizes

        # Hovers added through one view of the points are seen through all of them.
        add_hovers!(x_axis_vector_fields(graph).data.entities, string.(1:11); title = "X")
        @test hover_lines_texts(points_colors_vector_fields(graph).data.entities.hover_lines) == "X: " .* string.(1:11)
        return nothing
    end

    nested_test("mask") do
        graph.data.points.entities.mask = [true, true, true, true, true, true, false, false, false, false, false]

        nested_test("()") do
            test_html(graph, "points.mask.html")
            return nothing
        end

        nested_test("!hidden") do
            graph.configuration.x_axis.scale.include_hidden = false
            graph.configuration.y_axis.scale.include_hidden = false
            graph.data.points.colors.vector = collect(0:10)
            graph.data.points.sizes.vector = collect(0:10)
            graph.configuration.points.colors.scale.include_hidden = false
            graph.configuration.points.sizes.scale.include_hidden = false
            test_html(graph, "points.mask.!hidden.html")
            return nothing
        end
    end

    # The order is the draw order of the points; the later ones are on top. It applies with or without a mask.
    nested_test("order") do
        graph.data.points.entities.order = reverse(collect(1:11))
        graph.data.points.colors.vector = collect(0:10)

        nested_test("()") do
            test_html(graph, "points.order.html")
            return nothing
        end

        nested_test("mask") do
            graph.data.points.entities.mask = [true, true, true, true, true, true, false, false, false, false, false]
            test_html(graph, "points.order.mask.html")
            return nothing
        end
    end

    nested_test("hovers") do
        graph.data.points.entities.hover_lines = [["H: $(index)" for index in 1:11]]

        nested_test("()") do
            test_html(graph, "points.hovers.html")
            return nothing
        end

        # The names of the points are the first line of their hovers, titled by the points title.
        nested_test("names") do
            put_vector_names_data!(points_entities(graph), ["P$(index)" for index in 1:11])
            graph.configuration.points_title = "point"
            test_html(graph, "points.hovers.names.html")
            return nothing
        end
    end

    nested_test("color") do
        graph.configuration.points.colors.fixed = "red"
        test_html(graph, "points.color.html")
        return nothing
    end

    nested_test("position") do
        nested_test("edge") do
            graph.configuration.x_axis.position = EdgePosition
            graph.configuration.y_axis.position = EdgePosition
            graph.configuration.x_axis.title = "X"
            graph.configuration.y_axis.title = "Y"
            test_html(graph, "points.position.edge.html")
            return nothing
        end

        # A positioned axis keeps its title at the plot's edge.
        nested_test("title") do
            graph.configuration.x_axis.title = "X"
            graph.configuration.y_axis.title = "Y"
            test_html(graph, "points.position.title.html")
            return nothing
        end

        # The line at 0 makes the other axis show 0.
        nested_test("zero") do
            graph.data.y.vector .-= 50
            graph.configuration.x_axis.position = ZeroPosition
            graph.configuration.y_axis.position = ZeroPosition
            test_html(graph, "points.position.zero.html")
            return nothing
        end

        nested_test("value") do
            graph.configuration.x_axis.position = ValuePosition
            graph.configuration.x_axis.position_value = 25
            test_html(graph, "points.position.value.html")
            return nothing
        end
    end

    nested_test("horizontal") do
        graph.configuration.horizontal_bands.low.offset = 25
        graph.configuration.horizontal_bands.middle.offset = 50
        graph.configuration.horizontal_bands.high.offset = 75

        nested_test("()") do
            test_html(graph, "points.horizontal.html")
            return nothing
        end

        nested_test("fill") do
            graph.configuration.horizontal_bands.low.line.is_filled = true
            graph.configuration.horizontal_bands.middle.line.is_filled = true
            graph.configuration.horizontal_bands.high.line.is_filled = true

            graph.configuration.horizontal_bands.low.line.color = "green"
            graph.configuration.horizontal_bands.middle.line.color = "red"
            graph.configuration.horizontal_bands.high.line.color = "blue"

            test_html(graph, "points.horizontal.fill.html")
            return nothing
        end

        nested_test("width") do
            graph.configuration.horizontal_bands.low.line.width = 1
            graph.configuration.horizontal_bands.middle.line.width = 4
            graph.configuration.horizontal_bands.high.line.width = 8
            test_html(graph, "points.horizontal.width.html")
            return nothing
        end
    end

    nested_test("vertical") do
        graph.configuration.vertical_bands.low.offset = 25
        graph.configuration.vertical_bands.middle.offset = 50
        graph.configuration.vertical_bands.high.offset = 75

        nested_test("()") do
            test_html(graph, "points.vertical.html")
            return nothing
        end

        nested_test("fill") do
            graph.configuration.vertical_bands.low.line.is_filled = true
            graph.configuration.vertical_bands.middle.line.is_filled = true
            graph.configuration.vertical_bands.high.line.is_filled = true

            graph.configuration.vertical_bands.low.line.color = "green"
            graph.configuration.vertical_bands.middle.line.color = "red"
            graph.configuration.vertical_bands.high.line.color = "blue"

            test_html(graph, "points.vertical.fill.html")
            return nothing
        end

        nested_test("width") do
            graph.configuration.vertical_bands.low.line.width = 1
            graph.configuration.vertical_bands.middle.line.width = 4
            graph.configuration.vertical_bands.high.line.width = 8
            test_html(graph, "points.vertical.width.html")
            return nothing
        end
    end

    nested_test("diagonal") do
        nested_test("()") do
            graph.configuration.diagonal_bands.low.offset = -25
            graph.configuration.diagonal_bands.middle.offset = 0
            graph.configuration.diagonal_bands.high.offset = +25

            nested_test("()") do
                test_html(graph, "points.diagonal.html")
                return nothing
            end

            nested_test("fill") do
                graph.configuration.diagonal_bands.low.line.is_filled = true
                graph.configuration.diagonal_bands.middle.line.is_filled = true
                graph.configuration.diagonal_bands.high.line.is_filled = true

                graph.configuration.diagonal_bands.low.line.color = "green"
                graph.configuration.diagonal_bands.middle.line.color = "red"
                graph.configuration.diagonal_bands.high.line.color = "blue"

                test_html(graph, "points.diagonal.fill.html")
                return nothing
            end

            nested_test("width") do
                graph.configuration.diagonal_bands.low.line.width = 1
                graph.configuration.diagonal_bands.middle.line.width = 4
                graph.configuration.diagonal_bands.high.line.width = 8
                test_html(graph, "points.diagonal.width.html")
                return nothing
            end

            nested_test("percent") do
                graph.configuration.x_axis.scale.percent = true
                graph.configuration.y_axis.scale.percent = true
                test_html(graph, "points.diagonal.percent.html")
                return nothing
            end
        end

        nested_test("left") do
            graph.configuration.diagonal_bands.low.offset = 25
            graph.configuration.diagonal_bands.middle.offset = 50
            graph.configuration.diagonal_bands.high.offset = 75

            nested_test("()") do
                test_html(graph, "points.diagonal.left.html")
                return nothing
            end

            nested_test("fill") do
                graph.configuration.diagonal_bands.low.line.is_filled = true
                graph.configuration.diagonal_bands.middle.line.is_filled = true
                graph.configuration.diagonal_bands.high.line.is_filled = true

                graph.configuration.diagonal_bands.low.line.color = "green"
                graph.configuration.diagonal_bands.middle.line.color = "red"
                graph.configuration.diagonal_bands.high.line.color = "blue"

                test_html(graph, "points.diagonal.left.fill.html")
                return nothing
            end
        end

        nested_test("right") do
            graph.configuration.diagonal_bands.low.offset = -75
            graph.configuration.diagonal_bands.middle.offset = -50
            graph.configuration.diagonal_bands.high.offset = -25

            nested_test("()") do
                test_html(graph, "points.diagonal.right.html")
                return nothing
            end

            nested_test("fill") do
                graph.configuration.diagonal_bands.low.line.is_filled = true
                graph.configuration.diagonal_bands.middle.line.is_filled = true
                graph.configuration.diagonal_bands.high.line.is_filled = true

                graph.configuration.diagonal_bands.low.line.color = "green"
                graph.configuration.diagonal_bands.middle.line.color = "red"
                graph.configuration.diagonal_bands.high.line.color = "blue"

                test_html(graph, "points.diagonal.right.fill.html")
                return nothing
            end
        end
    end

    # A log axis and a log color bar label their powers of 10 from 0.001 to 1000 with the digits, keeping the digits
    # between them; a linear axis labels every tick with them.
    nested_test("ticks_digits") do
        fractions = exp10.(range(-4, 0; length = 11))
        graph.data.x.vector = fractions
        graph.configuration.x_axis.scale.log_base = Log10Base
        graph.configuration.x_axis.scale.percent = true
        graph.configuration.x_axis.scale.ticks_digits = 3
        graph.configuration.y_axis.scale.ticks_digits = 2
        graph.data.points.colors.vector = fractions
        graph.configuration.points.colors.scale.log_base = Log10Base
        graph.configuration.points.colors.scale.percent = true
        graph.configuration.points.colors.scale.ticks_digits = 3
        graph.configuration.points.colors.legend.show = true
        test_html(graph, "points.ticks_digits.html")
        return nothing
    end

    # A log2 axis shows its exponents with the digits.
    nested_test("ticks_digits_log2") do
        graph.data.y.vector = exp2.(range(-4, 0; length = 11))
        graph.configuration.y_axis.scale.log_base = Log2Base
        graph.configuration.y_axis.scale.ticks_digits = 1
        test_html(graph, "points.ticks_digits.log2.html")
        return nothing
    end

    nested_test("same_scale") do
        graph.configuration.same_scale = true

        nested_test("()") do
            test_html(graph, "points.same_scale.html")
            return nothing
        end

        nested_test("explicit") do
            graph.configuration.x_axis.scale.minimum = 20
            graph.configuration.x_axis.scale.maximum = 80
            test_html(graph, "points.same_scale.explicit.html")
            return nothing
        end

        # With a known size, the plot area is laid out at its final size, and the color bar follows it, so the excess
        # width is past the color bar.
        nested_test("sized") do
            graph.configuration.x_axis.scale.minimum = 0
            graph.configuration.x_axis.scale.maximum = 100
            graph.configuration.y_axis.scale.minimum = 0
            graph.configuration.y_axis.scale.maximum = 100
            graph.configuration.figure.size.width = 900
            graph.configuration.figure.size.height = 450
            graph.data.points.colors.vector = collect(0:10)
            graph.configuration.points.colors.legend.show = true
            graph.data.points.sizes.vector = collect(1:11)
            graph.data.points.sizes.title = "Sizes"
            graph.configuration.points.sizes.legend.show = true
            test_html(graph, "points.same_scale.sized.html")
            return nothing
        end

        # The titles of positioned axes follow the plot area laid out at its final size.
        nested_test("titles") do
            graph.configuration.x_axis.scale.minimum = 0
            graph.configuration.x_axis.scale.maximum = 100
            graph.configuration.y_axis.scale.minimum = 0
            graph.configuration.y_axis.scale.maximum = 100
            graph.configuration.figure.size.width = 900
            graph.configuration.figure.size.height = 450
            graph.configuration.x_axis.title = "X"
            graph.configuration.y_axis.title = "Y"
            test_html(graph, "points.same_scale.titles.html")
            return nothing
        end

        # Without a known size, the page fits the plot area as the page's width changes.
        nested_test("page") do
            graph.configuration.x_axis.scale.minimum = 0
            graph.configuration.x_axis.scale.maximum = 100
            graph.configuration.y_axis.scale.minimum = 0
            graph.configuration.y_axis.scale.maximum = 100
            graph.data.points.colors.vector = collect(0:10)
            graph.configuration.points.colors.legend.show = true
            graph.data.points.sizes.vector = collect(1:11)
            graph.data.points.sizes.title = "Sizes"
            graph.configuration.points.sizes.legend.show = true
            test_html(graph, "points.same_scale.page.html")
            return nothing
        end

        nested_test("minimum") do
            graph.configuration.y_axis.scale.minimum = -10
            test_html(graph, "points.same_scale.minimum.html")
            return nothing
        end

        nested_test("maximum") do
            graph.configuration.x_axis.scale.maximum = 120
            test_html(graph, "points.same_scale.maximum.html")
            return nothing
        end

        nested_test("log10") do
            graph.configuration.x_axis.scale.log_base = Log10Base
            graph.configuration.x_axis.scale.log_regularization = 1
            graph.configuration.y_axis.scale.log_base = Log10Base
            graph.configuration.y_axis.scale.log_regularization = 1
            test_html(graph, "points.same_scale.log10.html")
            return nothing
        end
    end

    nested_test("clamped") do
        graph.configuration.x_axis.scale.minimum = 20
        graph.configuration.x_axis.scale.maximum = 80
        graph.configuration.y_axis.scale.maximum = 60

        nested_test("()") do
            graph.configuration.points.colors.palette = Dict("Foo" => "red", "Bar" => "green", "Baz" => "blue")
            graph.configuration.points.colors.legend.show = true
            graph.data.points.colors.vector =
                ["Baz", "Foo", "Foo", "Bar", "Bar", "Foo", "Bar", "Foo", "Bar", "Foo", "Baz"]
            test_html(graph, "points.clamped.html")
            return nothing
        end

        # Without colors, the clamped points have the color of the other points, though they are a trace of their own.
        nested_test("uncolored") do
            test_html(graph, "points.clamped.uncolored.html")
            return nothing
        end

        # Each category's clamped points have the color which Plotly picks for the category's other points.
        nested_test("automatic") do
            graph.configuration.points.colors.palette = AutomaticColors()
            graph.configuration.points.colors.legend.show = true
            graph.data.points.colors.vector =
                ["Baz", "Foo", "Foo", "Bar", "Bar", "Foo", "Bar", "Foo", "Bar", "Foo", "Baz"]
            test_html(graph, "points.clamped.automatic.html")
            return nothing
        end
    end

    nested_test("log") do
        for (log_name, log_base) in (("log10", Log10Base), ("log2", Log2Base))
            nested_test(log_name) do
                graph.configuration.x_axis.scale.log_base = log_base
                graph.configuration.x_axis.scale.log_regularization = 1
                graph.configuration.y_axis.scale.log_base = log_base
                graph.configuration.y_axis.scale.log_regularization = 1

                nested_test("()") do
                    test_html(graph, "points.$(log_name).html")
                    return nothing
                end

                nested_test("bands") do
                    graph.configuration.vertical_bands.low.offset = 5
                    graph.configuration.vertical_bands.middle.offset = 20
                    graph.configuration.vertical_bands.high.offset = 50
                    graph.configuration.horizontal_bands.low.offset = 5
                    graph.configuration.horizontal_bands.middle.offset = 20
                    graph.configuration.horizontal_bands.high.offset = 50

                    nested_test("()") do
                        test_html(graph, "points.$(log_name).bands.html")
                        return nothing
                    end

                    nested_test("fill") do
                        graph.configuration.vertical_bands.low.line.is_filled = true
                        graph.configuration.vertical_bands.middle.line.is_filled = true
                        graph.configuration.vertical_bands.high.line.is_filled = true
                        graph.configuration.horizontal_bands.low.line.is_filled = true
                        graph.configuration.horizontal_bands.middle.line.is_filled = true
                        graph.configuration.horizontal_bands.high.line.is_filled = true

                        graph.configuration.vertical_bands.low.line.color = "green"
                        graph.configuration.vertical_bands.middle.line.color = "red"
                        graph.configuration.vertical_bands.high.line.color = "blue"
                        graph.configuration.horizontal_bands.low.line.color = "green"
                        graph.configuration.horizontal_bands.middle.line.color = "red"
                        graph.configuration.horizontal_bands.high.line.color = "blue"

                        test_html(graph, "points.$(log_name).bands.fill.html")
                        return nothing
                    end
                end

                nested_test("diagonal") do
                    graph.configuration.diagonal_bands.low.offset = 1 / sqrt(10)
                    graph.configuration.diagonal_bands.middle.offset = 1
                    graph.configuration.diagonal_bands.high.offset = sqrt(10)

                    nested_test("()") do
                        test_html(graph, "points.$(log_name).diagonal.html")
                        return nothing
                    end

                    nested_test("fill") do
                        graph.configuration.diagonal_bands.low.line.is_filled = true
                        graph.configuration.diagonal_bands.middle.line.is_filled = true
                        graph.configuration.diagonal_bands.high.line.is_filled = true

                        graph.configuration.diagonal_bands.low.line.color = "green"
                        graph.configuration.diagonal_bands.middle.line.color = "red"
                        graph.configuration.diagonal_bands.high.line.color = "blue"

                        test_html(graph, "points.$(log_name).diagonal.fill.html")
                        return nothing
                    end

                    nested_test("percent") do
                        graph.configuration.x_axis.scale.percent = true
                        graph.configuration.y_axis.scale.percent = true
                        test_html(graph, "points.$(log_name).diagonal.percent.html")
                        return nothing
                    end
                end

                nested_test("hovers") do
                    graph.data.points.entities.hover_lines = [["H: $(index)" for index in 1:11]]
                    test_html(graph, "points.$(log_name).hovers.html")
                    return nothing
                end
            end
        end
    end

    nested_test("edges") do
        graph.data.edges.points = [(1, 7), (2, 8), (3, 9), (4, 10), (5, 11)]
        nested_test("()") do
            test_html(graph, "points.edges.html")
            return nothing
        end

        # The outline of an edge is a wider solid line drawn just before it, and an outline width of 0 draws none.
        nested_test("outline") do
            nested_test("none") do
                graph.configuration.points.outline_width = 0
                graph.configuration.edges.outline_width = 0
                test_html(graph, "points.edges.outline.none.html")
                return nothing
            end

            nested_test("black") do
                graph.configuration.points.outline_width = 2
                graph.configuration.points.outline_color = "black"
                graph.configuration.edges.outline_width = 2
                graph.configuration.edges.outline_color = "black"
                graph.configuration.edges_style = DashLine
                test_html(graph, "points.edges.outline.black.html")
                return nothing
            end
        end

        nested_test("mask") do
            graph.data.edges.entities.mask = [true, true, true, false, false]
            test_html(graph, "points.edges.mask.html")
            return nothing
        end

        nested_test("below") do
            graph.configuration.edges_over_points = false
            test_html(graph, "points.edges.below.html")
            return nothing
        end

        nested_test("style") do
            graph.configuration.edges_style = DashLine
            test_html(graph, "points.edges.style.html")
            return nothing
        end

        nested_test("styles") do
            graph.data.edges.styles = [SolidLine, DashLine, DashDotLine, DotLine, SolidLine]
            test_html(graph, "points.edges.styles.html")
            return nothing
        end

        nested_test("hovers") do
            graph.data.edges.entities.hover_lines = [["E: $(index)" for index in 1:5]]
            test_html(graph, "points.edges.hovers.html")
            return nothing
        end

        nested_test("named") do
            graph.data.edges.colors.vector = ["red", "yellow", "green", "cyan", "blue"]
            test_html(graph, "points.edges.named.html")
            return nothing
        end

        nested_test("categorical") do
            graph.configuration.edges.colors.palette = Dict("Foo" => "red", "Bar" => "green", "Baz" => "blue")
            graph.data.edges.colors.vector = ["Foo", "Bar", "Baz", "Bar", "Foo"]

            nested_test("()") do
                test_html(graph, "points.edges.categorical.html")
                return nothing
            end

            nested_test("legend") do
                graph.configuration.edges.colors.legend.show = true

                nested_test("()") do
                    test_html(graph, "points.edges.categorical.legend.html")
                    return nothing
                end

                # The edges of the empty category are drawn in its color, but it isn't in the legend.
                nested_test("empty") do
                    graph.configuration.edges.colors.palette =
                        Dict("Foo" => "red", "Bar" => "green", "Baz" => "blue", "" => "grey")
                    graph.data.edges.colors.vector = ["Foo", "", "Baz", "", "Foo"]
                    test_html(graph, "points.edges.categorical.legend.empty.html")
                    return nothing
                end
            end

            nested_test("priorities") do
                graph.data.edges.entities.order = reverse!(collect(1:5))
                test_html(graph, "points.edges.categorical.priorities.html")
                return nothing
            end
        end

        # The edges of the empty value are drawn in the empty color, and the points after them keep the colors Plotly
        # would pick without them.
        nested_test("automatic") do
            graph.configuration.edges_over_points = false
            graph.configuration.edges.colors.palette = AutomaticColors()
            graph.configuration.edges.colors.legend.show = true
            graph.configuration.points.colors.palette = AutomaticColors()
            graph.data.points.colors.vector =
                ["Foo", "Bar", "Baz", "Bar", "Foo", "Bar", "Baz", "Bar", "Foo", "Bar", "Baz"]
            graph.data.edges.colors.vector = ["Foo", "", "Baz", "", "Foo"]
            test_html(graph, "points.edges.automatic.empty.html")
            return nothing
        end

        nested_test("size") do
            graph.configuration.edges.sizes.fixed = 12
            test_html(graph, "points.edges.size.html")
            return nothing
        end

        nested_test("sizes") do
            graph.data.edges.sizes.vector = collect(1:5)

            nested_test("()") do
                test_html(graph, "points.edges.sizes.html")
                return nothing
            end

            nested_test("legend") do
                graph.data.edges.sizes.title = "Edges"
                graph.configuration.edges.sizes.legend.show = true
                test_html(graph, "points.edges.sizes.legend.html")
                return nothing
            end
        end
    end

    nested_test("selection") do
        nested_test("box") do
            graph.data.selection.box = (25, 75, 5, 50)
            test_html(graph, "points.selection.box.html")
            return nothing
        end

        nested_test("polygon") do
            graph.data.selection.polygon = [(10, 0), (90, 40), (70, 90), (0, 30)]
            test_html(graph, "points.selection.polygon.html")
            return nothing
        end

        nested_test("log") do
            graph.configuration.x_axis.scale.log_base = Log10Base
            graph.configuration.y_axis.scale.log_base = Log2Base
            graph.configuration.x_axis.scale.log_regularization = 1
            graph.configuration.y_axis.scale.log_regularization = 1
            graph.data.selection.polygon = [(10, 0), (90, 40), (70, 90), (0, 30)]
            test_html(graph, "points.selection.log.html")
            return nothing
        end

        nested_test("flip_graph_axes") do
            nested_test("box") do
                graph.data.selection.box = (25, 75, 5, 50)
                for box in (flip_graph_axes(graph).data.selection.box, flip_graph_axes!(graph).data.selection.box)
                    @test (box.x0, box.x1, box.y0, box.y1) == (5, 50, 25, 75)
                end
            end

            nested_test("polygon") do
                graph.data.selection.polygon = [(10, 0), (90, 40), (70, 90)]
                for polygon in
                    (flip_graph_axes(graph).data.selection.polygon, flip_graph_axes!(graph).data.selection.polygon)
                    @test [(point.x, point.y) for point in polygon] == [(0, 10), (40, 90), (90, 70)]
                end
            end
        end
    end

    nested_test("continuous") do
        graph.data.points.colors.vector = collect(0:10)

        nested_test("()") do
            test_html(graph, "points.continuous.html")
            return nothing
        end

        nested_test("named") do
            graph.configuration.points.colors.palette = "Viridis"
            test_html(graph, "points.continuous.named.html")
            return nothing
        end

        nested_test("scale") do
            graph.configuration.points.colors.palette = [-1 => "red", 10 => "blue"]
            nested_test("()") do
                test_html(graph, "points.continuous.scale.html")
                return nothing
            end

            nested_test("legend") do
                graph.configuration.points.colors.legend.show = true
                test_html(graph, "points.continuous.scale.legend.html")
                return nothing
            end
        end

        nested_test("legend") do
            graph.configuration.points.colors.legend.show = true
            test_html(graph, "points.continuous.legend.html")
            return nothing
        end

        nested_test("log") do
            for (log_name, log_base) in (("log10", Log10Base), ("log2", Log2Base))
                nested_test(log_name) do
                    graph.configuration.points.colors.scale.log_base = log_base
                    graph.configuration.points.colors.scale.log_regularization = 1

                    nested_test("()") do
                        test_html(graph, "points.continuous.$(log_name).html")
                        return nothing
                    end

                    nested_test("legend") do
                        graph.configuration.points.colors.legend.show = true
                        graph.data.points.colors.title = "Colors"

                        nested_test("()") do
                            test_html(graph, "points.continuous.$(log_name).legend.html")
                            return nothing
                        end

                        nested_test("width") do
                            graph.configuration.figure.size.width = 900
                            test_html(graph, "points.continuous.$(log_name).legend.width.html")
                            return nothing
                        end

                        # A color bar for the log colors, followed by a color bar for the linear borders colors.
                        nested_test("borders") do
                            graph.data.borders.colors.vector = collect(0:10)
                            graph.configuration.borders.colors.legend.show = true
                            graph.data.borders.colors.title = "Borders"
                            test_html(graph, "points.continuous.$(log_name).legend.borders.html")
                            return nothing
                        end

                        # A legend for the categorical borders colors, followed by a color bar for the log colors.
                        nested_test("categorical") do
                            graph.data.borders.colors.vector =
                                ["Foo", "Bar", "Foo", "Bar", "Foo", "Bar", "Foo", "Bar", "Foo", "Bar", "Foo"]
                            graph.configuration.borders.colors.palette = Dict("Foo" => "red", "Bar" => "green")
                            graph.configuration.borders.colors.legend.show = true
                            test_html(graph, "points.continuous.$(log_name).legend.categorical.html")
                            return nothing
                        end

                        # Each legend's entries (or color bar's tick labels) and title have their own sizes, and so
                        # do each axis' tick labels and title. The side panel and the margins follow them.
                        nested_test("fonts") do
                            graph.data.borders.colors.vector =
                                ["Foo", "Bar", "Foo", "Bar", "Foo", "Bar", "Foo", "Bar", "Foo", "Bar", "Foo"]
                            graph.data.borders.colors.title = "Borders"
                            graph.configuration.borders.colors.palette = Dict("Foo" => "red", "Bar" => "green")
                            graph.configuration.borders.colors.legend.show = true
                            graph.configuration.borders.colors.legend.font.size = 20
                            graph.configuration.borders.colors.legend.title_font.size = 24
                            graph.configuration.points.colors.legend.font.size = 16
                            graph.configuration.points.colors.legend.title_font.size = 8
                            graph.configuration.x_axis.title = "X"
                            graph.configuration.x_axis.ticks_font.size = 20
                            graph.configuration.x_axis.title_font.size = 24
                            graph.configuration.y_axis.title = "Y"
                            graph.configuration.y_axis.ticks_font.size = 8
                            graph.configuration.y_axis.title_font.size = 10

                            nested_test("()") do
                                test_html(graph, "points.continuous.$(log_name).legend.fonts.html")
                                return nothing
                            end

                            # Bold and italic texts take the widths of their Lato face.
                            nested_test("styled") do
                                graph.configuration.borders.colors.legend.font.is_bold = true
                                graph.configuration.borders.colors.legend.title_font.is_italic = true
                                graph.configuration.points.colors.legend.font.is_italic = true
                                graph.configuration.x_axis.ticks_font.is_italic = true
                                graph.configuration.x_axis.title_font.is_bold = true
                                graph.configuration.y_axis.ticks_font.is_bold = true
                                graph.configuration.y_axis.title_font.is_italic = true
                                test_html(graph, "points.continuous.$(log_name).legend.fonts.styled.html")
                                return nothing
                            end
                        end
                    end
                end
            end
        end
    end

    nested_test("named") do
        graph.data.points.colors.vector =
            ["red", "yellow", "green", "cyan", "blue", "magenta", "blue", "cyan", "green", "yellow", "red"]
        test_html(graph, "points.named.html")
        return nothing
    end

    nested_test("categorical") do
        graph.configuration.points.colors.palette = Dict("Foo" => "red", "Bar" => "green", "Baz" => "blue")
        graph.data.points.colors.vector = ["Foo", "Bar", "Baz", "Bar", "Foo", "Bar", "Baz", "Bar", "Foo", "Bar", "Baz"]

        nested_test("()") do
            test_html(graph, "points.categorical.html")
            return nothing
        end

        nested_test("legend") do
            graph.configuration.points.colors.legend.show = true

            nested_test("()") do
                test_html(graph, "points.categorical.legend.html")
                return nothing
            end

            # Only the categories of shown points are in the legend: neither `Qux`, which no point has, nor `Baz`,
            # whose points are all hidden.
            nested_test("absent") do
                graph.configuration.points.colors.palette =
                    Dict("Foo" => "red", "Bar" => "green", "Baz" => "blue", "Qux" => "black")
                graph.data.points.entities.mask = [true, true, false, true, true, true, false, true, true, true, false]
                test_html(graph, "points.categorical.legend.absent.html")
                return nothing
            end

            # The points of the empty category are drawn in its color, but it isn't in the legend.
            nested_test("empty") do
                graph.configuration.points.colors.palette =
                    Dict("Foo" => "red", "Bar" => "green", "Baz" => "blue", "" => "grey")
                graph.data.points.colors.vector = ["Foo", "", "Baz", "", "Foo", "", "Baz", "", "Foo", "", "Baz"]
                test_html(graph, "points.categorical.legend.empty.html")
                return nothing
            end

            # A legend without entries isn't shown at all.
            nested_test("none") do
                graph.configuration.points.colors.palette =
                    Dict("Foo" => "red", "Bar" => "green", "Baz" => "blue", "" => "grey")
                graph.data.points.colors.vector = fill("", 11)
                test_html(graph, "points.categorical.legend.none.html")
                return nothing
            end

            # A legend taller than the plot is split into columns, and only the first has the title.
            nested_test("columns") do
                categories = ["C$(index)" for index in 1:11]
                colors =
                    ["red", "orange", "yellow", "green", "cyan", "blue", "purple", "magenta", "brown", "grey", "black"]
                graph.configuration.points.colors.palette = OrderedDict(zip(categories, colors))
                graph.data.points.colors.vector = categories
                graph.data.points.colors.title = "Categories"
                graph.configuration.figure.size.height = 250

                nested_test("()") do
                    test_html(graph, "points.categorical.legend.columns.html")
                    return nothing
                end

                # A color scale may be placed below the last column.
                nested_test("scale") do
                    graph.data.borders.colors.vector = collect(0:10)
                    graph.configuration.borders.colors.legend.show = true
                    graph.data.borders.colors.title = "Borders"
                    test_html(graph, "points.categorical.legend.columns.scale.html")
                    return nothing
                end

                # A legend with a configured height isn't split.
                nested_test("height") do
                    graph.configuration.points.colors.legend.height = 1.0
                    test_html(graph, "points.categorical.legend.columns.height.html")
                    return nothing
                end
            end
        end

        nested_test("ordered") do
            graph.configuration.points.colors.palette = OrderedDict("Foo" => "red", "Bar" => "green", "Baz" => "blue")
            graph.configuration.points.colors.legend.show = true
            test_html(graph, "points.categorical.ordered.html")
            return nothing
        end

        nested_test("named") do
            graph.configuration.points.colors.palette = NamedArray(["red", "green", "blue"], (["Foo", "Bar", "Baz"],))
            graph.configuration.points.colors.legend.show = true
            test_html(graph, "points.categorical.named.html")
            return nothing
        end

        nested_test("mask") do
            graph.data.points.entities.mask = [true, true, true, true, true, true, false, false, false, false, false]
            test_html(graph, "points.categorical.mask.html")
            return nothing
        end

        nested_test("priorities") do
            graph.data.points.entities.order = reverse(collect(1:11))
            test_html(graph, "points.points.categorical.priorities.html")
            return nothing
        end
    end

    nested_test("automatic") do
        graph.configuration.points.colors.palette = AutomaticColors()
        graph.data.points.colors.vector = ["Foo", "Bar", "Baz", "Bar", "Foo", "Bar", "Baz", "Bar", "Foo", "Bar", "Baz"]

        nested_test("()") do
            test_html(graph, "points.automatic.html")
            return nothing
        end

        nested_test("legend") do
            graph.configuration.points.colors.legend.show = true
            test_html(graph, "points.automatic.legend.html")
            return nothing
        end

        # The empty value is drawn in the empty color, has no legend entry, and doesn't shift the colors Plotly picks
        # for the categories after it.
        nested_test("empty") do
            graph.configuration.points.colors.legend.show = true
            graph.data.points.colors.vector = ["Foo", "", "Baz", "Bar", "Foo", "", "Baz", "Bar", "Foo", "Bar", "Baz"]

            nested_test("()") do
                test_html(graph, "points.automatic.empty.html")
                return nothing
            end

            nested_test("color") do
                graph.configuration.points.colors.palette = AutomaticColors(; empty_color = "black")
                test_html(graph, "points.automatic.empty.color.html")
                return nothing
            end

            # Without an empty color, a hidden point may have an empty value.
            nested_test("hidden") do
                graph.configuration.points.colors.palette = AutomaticColors(; empty_color = nothing)
                graph.data.points.entities.mask = .!isempty.(graph.data.points.colors.vector)
                test_html(graph, "points.automatic.empty.hidden.html")
                return nothing
            end
        end
    end

    nested_test("size") do
        graph.configuration.points.sizes.fixed = 12
        test_html(graph, "points.size.html")
        return nothing
    end

    nested_test("sizes") do
        graph.data.points.sizes.vector = collect(0:10)

        nested_test("()") do
            test_html(graph, "points.sizes.html")
            return nothing
        end

        nested_test("legend") do
            graph.configuration.points.sizes.legend.show = true
            graph.data.points.sizes.title = "Sizes"

            nested_test("()") do
                test_html(graph, "points.sizes.legend.html")
                return nothing
            end

            nested_test("configuration") do
                graph.data.points.sizes.title = nothing
                graph.configuration.points.sizes.title = "Sizes"
                test_html(graph, "points.sizes.legend.configuration.html")
                return nothing
            end

            # The title of the data overrides the title of the configuration.
            nested_test("override") do
                graph.configuration.points.sizes.title = "Configuration"
                test_html(graph, "points.sizes.legend.override.html")
                return nothing
            end

            for (log_name, log_base) in (("log10", Log10Base), ("log2", Log2Base))
                nested_test(log_name) do
                    graph.configuration.points.sizes.scale.log_base = log_base
                    graph.configuration.points.sizes.scale.log_regularization = 1
                    test_html(graph, "points.sizes.legend.$(log_name).html")
                    return nothing
                end
            end

            # The values below the minimum are clamped to it, so the smallest entry is at the minimum.
            nested_test("minimum") do
                graph.configuration.points.sizes.scale.minimum = 3
                test_html(graph, "points.sizes.legend.minimum.html")
                return nothing
            end

            # The legend of sizes takes the slot after the color bars (of log colors and of linear colors).
            nested_test("colors") do
                graph.data.points.colors.vector = collect(0:10)
                graph.configuration.points.colors.scale.log_base = Log10Base
                graph.configuration.points.colors.scale.log_regularization = 1
                graph.configuration.points.colors.legend.show = true
                graph.data.points.colors.title = "Colors"
                graph.data.borders.colors.vector = collect(0:10)
                graph.configuration.borders.colors.legend.show = true
                graph.data.borders.colors.title = "Borders"
                test_html(graph, "points.sizes.legend.colors.html")
                return nothing
            end

            # The legend of sizes takes the slot after the categorical legend.
            nested_test("categorical") do
                graph.data.points.colors.vector =
                    ["Foo", "Bar", "Baz", "Foo", "Bar", "Baz", "Foo", "Bar", "Baz", "Foo", "Bar"]
                graph.configuration.points.colors.palette = Dict("Foo" => "red", "Bar" => "green", "Baz" => "blue")
                graph.configuration.points.colors.legend.show = true
                graph.data.points.colors.title = "Colors"
                test_html(graph, "points.sizes.legend.categorical.html")
                return nothing
            end
        end
    end

    nested_test("borders") do
        nested_test("continuous") do
            graph.data.borders.colors.vector = collect(0:10)

            nested_test("()") do
                test_html(graph, "points.borders.continuous.html")
                return nothing
            end

            nested_test("legend") do
                graph.configuration.borders.colors.legend.show = true
                test_html(graph, "points.borders.continuous.legend.html")
                return nothing
            end
        end

        nested_test("named") do
            graph.data.borders.colors.vector =
                ["red", "yellow", "green", "cyan", "blue", "magenta", "blue", "cyan", "green", "yellow", "red"]

            nested_test("()") do
                test_html(graph, "points.borders.named.html")
                return nothing
            end

            # The borders have their own outline, so a point shows its fill, its outline, its border, and its border's
            # outline.
            nested_test("outline") do
                graph.configuration.borders.outline_width = 2
                graph.configuration.borders.outline_color = "black"
                test_html(graph, "points.borders.named.outline.html")
                return nothing
            end
        end

        nested_test("categorical") do
            graph.configuration.borders.colors.palette = Dict("Foo" => "red", "Bar" => "green", "Baz" => "blue")
            graph.data.borders.colors.vector =
                ["Foo", "Bar", "Baz", "Bar", "Foo", "Bar", "Baz", "Bar", "Foo", "Bar", "Baz"]

            nested_test("()") do
                test_html(graph, "points.borders.categorical.html")
                return nothing
            end

            nested_test("legend") do
                graph.configuration.borders.colors.legend.show = true

                nested_test("()") do
                    test_html(graph, "points.borders.categorical.legend.html")
                    return nothing
                end

                # The points' legend has no entries, so the borders' legend is the only one.
                nested_test("empty") do
                    graph.configuration.points.colors.palette = Dict("Foo" => "red", "" => "grey")
                    graph.configuration.points.colors.legend.show = true
                    graph.data.points.colors.vector = fill("", 11)
                    test_html(graph, "points.borders.categorical.legend.empty.html")
                    return nothing
                end
            end
        end

        # The borders of the empty value are drawn in the empty color, and the points after them keep the colors Plotly
        # would pick without them.
        nested_test("automatic") do
            graph.configuration.borders.colors.palette = AutomaticColors()
            graph.configuration.points.colors.palette = AutomaticColors()
            graph.data.borders.colors.vector = ["Foo", "", "Baz", "Bar", "Foo", "", "Baz", "Bar", "Foo", "Bar", "Baz"]
            graph.data.points.colors.vector =
                ["Foo", "Bar", "Baz", "Bar", "Foo", "Bar", "Baz", "Bar", "Foo", "Bar", "Baz"]
            test_html(graph, "points.borders.automatic.empty.html")
            return nothing
        end

        nested_test("size") do
            graph.configuration.borders.sizes.fixed = 12
            test_html(graph, "points.borders.size.html")
            return nothing
        end

        nested_test("sizes") do
            nested_test("()") do
                graph.data.borders.sizes.vector = collect(0:10)
                test_html(graph, "points.borders.sizes.html")
                return nothing
            end

            nested_test("legend") do
                graph.data.borders.sizes.vector = collect(0:10)
                graph.data.borders.sizes.title = "Borders"
                graph.configuration.borders.sizes.legend.show = true
                test_html(graph, "points.borders.sizes.legend.html")
                return nothing
            end

            nested_test("size") do
                graph.configuration.points.sizes.fixed = 12
                graph.data.borders.sizes.vector = collect(0:10)
                test_html(graph, "points.borders.sizes.size.html")
                return nothing
            end

            nested_test("sizes") do
                graph.data.points.sizes.vector = reverse(collect(0:10))
                graph.data.borders.sizes.vector = collect(0:10)
                test_html(graph, "points.borders.sizes.sizes.html")
                return nothing
            end
        end
    end

    nested_test("offsets") do
        graph.data.edges.points = [(1, 7), (2, 8), (3, 9), (4, 10), (5, 11)]

        graph.data.figure_title = "Figure"
        graph.data.x.title = "X Axis"
        graph.data.y.title = "Y Axis"

        graph.data.points.colors.title = "Points"
        graph.data.borders.colors.title = "Borders"
        graph.data.edges.colors.title = "Edges"

        graph.configuration.borders.colors.legend.show = true
        graph.configuration.points.colors.legend.show = true
        graph.configuration.edges.colors.legend.show = true

        nested_test("no-colors") do
            graph.configuration.points.colors.palette = Dict("Foo-P" => "red", "Bar-P" => "green", "Baz-P" => "blue")
            graph.data.points.colors.vector =
                ["Foo-P", "Bar-P", "Baz-P", "Bar-P", "Foo-P", "Bar-P", "Baz-P", "Bar-P", "Foo-P", "Bar-P", "Baz-P"]

            graph.configuration.borders.colors.palette = Dict("Foo-B" => "red", "Bar-B" => "green", "Baz-B" => "blue")
            graph.data.borders.colors.vector =
                ["Foo-B", "Bar-B", "Baz-B", "Bar-B", "Foo-B", "Bar-B", "Baz-B", "Bar-B", "Foo-B", "Bar-B", "Baz-B"]

            graph.configuration.edges.colors.palette = Dict("Foo-E" => "red", "Bar-E" => "green", "Baz-E" => "blue")
            graph.data.edges.colors.vector = ["Foo-E", "Bar-E", "Baz-E", "Bar-E", "Foo-E"]

            test_html(graph, "points.offsets.no-colors.html")
            return nothing
        end

        nested_test("one-colors") do
            graph.configuration.points.colors.palette = [0 => "red", 10 => "blue"]
            graph.data.points.colors.vector = collect(0:10)

            graph.configuration.borders.colors.palette = Dict("Foo-B" => "red", "Bar-B" => "green", "Baz-B" => "blue")
            graph.data.borders.colors.vector =
                ["Foo-B", "Bar-B", "Baz-B", "Bar-B", "Foo-B", "Bar-B", "Baz-B", "Bar-B", "Foo-B", "Bar-B", "Baz-B"]

            graph.configuration.edges.colors.palette = Dict("Foo-E" => "red", "Bar-E" => "green", "Baz-E" => "blue")
            graph.data.edges.colors.vector = ["Foo-E", "Bar-E", "Baz-E", "Bar-E", "Foo-E"]

            test_html(graph, "points.offsets.one-colors.html")
            return nothing
        end

        nested_test("two-colors") do
            graph.configuration.points.colors.palette = [0 => "red", 10 => "blue"]
            graph.data.points.colors.vector = collect(0:10)

            graph.configuration.borders.colors.palette = [0 => "blue", 10 => "green"]
            graph.data.borders.colors.vector = collect(0:10)

            graph.configuration.edges.colors.palette = Dict("Foo-E" => "red", "Bar-E" => "green", "Baz-E" => "blue")
            graph.data.edges.colors.vector = ["Foo-E", "Bar-E", "Baz-E", "Bar-E", "Foo-E"]

            test_html(graph, "points.offsets.two-colors.html")
            return nothing
        end

        # The margins and the side panel hold every line of the figure's, the axes', the legends' and the color bar's
        # titles.
        nested_test("lines") do
            graph.data.figure_title = "Figure<br>Title"
            graph.data.x.title = "X<br>Axis"
            graph.data.y.title = "Y<br>Axis<br>Title"

            graph.data.points.colors.title = "Points<br>Color<br>Bar"
            graph.configuration.points.colors.palette = [0 => "red", 10 => "blue"]
            graph.data.points.colors.vector = collect(0:10)

            graph.data.borders.colors.title = "Borders<br>Legend"
            graph.configuration.borders.colors.palette = Dict("Foo-B" => "red", "Bar-B" => "green", "Baz-B" => "blue")
            graph.data.borders.colors.vector =
                ["Foo-B", "Bar-B", "Baz-B", "Bar-B", "Foo-B", "Bar-B", "Baz-B", "Bar-B", "Foo-B", "Bar-B", "Baz-B"]

            graph.configuration.edges.colors.palette = Dict("Foo-E" => "red", "Bar-E" => "green", "Baz-E" => "blue")
            graph.data.edges.colors.vector = ["Foo-E", "Bar-E", "Baz-E", "Bar-E", "Foo-E"]

            test_html(graph, "points.offsets.lines.html")
            return nothing
        end
    end

    nested_test("density") do
        graph.data.x.vector = [
            0.2698393176826803,
            0.21199888259395777,
            -1.1403772919081927,
            0.015375662421357001,
            -1.067372097104871,
            -0.05131680407322392,
            1.1476690271171557,
            0.2619998741581797,
            -0.3294624837610639,
            0.3990906575326256,
            0.016185972979333094,
            -0.6295842065710322,
            1.74273570356108,
            -1.612316716623975,
            -1.2696818434826393,
            -2.3942962323946806,
            -0.0683194741744384,
            -0.6991502371264332,
            1.3005476302710504,
            -0.3156364801379863,
        ]
        graph.data.y.vector = [
            -0.1764741545510277,
            0.5007984744043152,
            -1.0092288051861404,
            0.28862095432807144,
            0.3216029374844889,
            1.1177946117474804,
            0.11865114901055787,
            -2.173777902643006,
            -0.5131646448399668,
            -0.4180196978042471,
            -1.7758801658517032,
            0.5019767811414706,
            0.6519383169746722,
            1.306115558967419,
            -0.6077449865370641,
            0.6968047575410379,
            1.7053341710917538,
            -0.6584463274588279,
            0.9034430051864035,
            -0.631083973233279,
        ]
        # The density of the environment of each point, as a kernel density estimate gives it.
        graph.data.points.colors.vector = Float32[
            0.1412793,
            0.124310866,
            0.09647551,
            0.14162605,
            0.08003335,
            0.09455735,
            0.069288544,
            0.06840274,
            0.14863892,
            0.113590084,
            0.0717934,
            0.095127925,
            0.07026497,
            0.048160434,
            0.09732084,
            0.04597382,
            0.0656635,
            0.1372394,
            0.074083805,
            0.14332993,
        ]
        graph.configuration.points.colors.palette = "Viridis"
        graph.configuration.points.sizes.fixed = 16
        graph.configuration.figure.size.width = 200
        graph.configuration.figure.size.height = 200
        graph.configuration.x_axis.scale.minimum = -3
        graph.configuration.y_axis.scale.minimum = -3
        graph.configuration.x_axis.scale.maximum = 3
        graph.configuration.y_axis.scale.maximum = 3

        nested_test("()") do
            return test_html(graph, "points.density.html")
        end

        nested_test("priorities") do
            graph.data.points.entities.order = sortperm(graph.data.points.colors.vector)
            return test_html(graph, "points.density.priorities.html")
        end
    end
end

nested_test("line") do
    graph = line_graph(;
        x = VectorTitledData(; vector = collect(0:10) .* 10),
        y = VectorTitledData(; vector = collect(0:10) .^ 2),
    )

    nested_test("entities") do
        @test points_entities(graph) === graph.data.points
    end

    nested_test("same_scale") do
        graph.configuration.same_scale = true
        test_html(graph, "line.same_scale.html")
        return nothing
    end

    nested_test("flip_graph_axes") do
        x, y = graph.data.x, graph.data.y
        flipped = flip_graph_axes(graph)
        @test flipped.data.x === y
        @test flipped.data.y === x
        @test flip_graph_axes!(graph) === graph
        @test graph.data.x === y
        @test graph.data.y === x
    end

    nested_test("()") do
        test_html(graph, "line.html")
        return nothing
    end

    nested_test("fields") do
        fields = x_axis_vector_fields(graph)
        @test fields.data.values === graph.data.x
        @test fields.data.entities === graph.data.points
        @test fields.configuration.axis === graph.configuration.x_axis

        fields = y_axis_vector_fields(graph)
        @test fields.data.values === graph.data.y
        @test fields.data.entities === graph.data.points
        @test fields.configuration.axis === graph.configuration.y_axis
        return nothing
    end

    nested_test("hovers") do
        graph.data.points.hover_lines = [["H: $(index)" for index in 1:11]]
        test_html(graph, "line.hovers.html")
        return nothing
    end

    nested_test("mask") do
        graph.data.points.mask = [true, true, true, true, true, true, false, false, false, false, false]

        nested_test("()") do
            test_html(graph, "line.mask.html")
            return nothing
        end

        nested_test("!hidden") do
            graph.configuration.x_axis.scale.include_hidden = false
            graph.configuration.y_axis.scale.include_hidden = false
            test_html(graph, "line.mask.!hidden.html")
            return nothing
        end
    end

    nested_test("width") do
        graph.configuration.line.width = 8
        test_html(graph, "line.width.html")
        return nothing
    end

    nested_test("color") do
        graph.configuration.line.color = "red"
        test_html(graph, "line.color.html")
        return nothing
    end

    nested_test("style") do
        graph.configuration.line.style = DashLine
        test_html(graph, "line.style.html")
        return nothing
    end

    nested_test("fill") do
        graph.configuration.line.is_filled = true
        test_html(graph, "line.fill.html")
        return nothing
    end

    nested_test("log") do
        for (log_name, log_base) in (("log10", Log10Base), ("log2", Log2Base))
            nested_test(log_name) do
                graph.configuration.x_axis.scale.log_base = log_base
                graph.configuration.x_axis.scale.log_regularization = 1
                graph.configuration.y_axis.scale.log_base = log_base
                graph.configuration.y_axis.scale.log_regularization = 1

                nested_test("()") do
                    test_html(graph, "line.$(log_name).html")
                    return nothing
                end

                nested_test("fill") do
                    graph.configuration.line.is_filled = true
                    test_html(graph, "line.$(log_name).fill.html")
                    return nothing
                end
            end
        end
    end

    nested_test("points") do
        graph.configuration.show_points = true

        nested_test("()") do
            test_html(graph, "line.points.html")
            return nothing
        end

        nested_test("size") do
            graph.configuration.points_size = 8
            test_html(graph, "line.points.size.html")
            return nothing
        end

        nested_test("color") do
            graph.configuration.line.color = "green"
            graph.configuration.points_color = "red"
            test_html(graph, "line.points.color.html")
            return nothing
        end
    end
end

nested_test("lines") do
    graph = lines_graph(;
        lines = [
            LineData(;
                x = VectorTitledData(; vector = collect(0:10) .* 10),
                y = VectorTitledData(; vector = collect(0:10) .^ 2),
            ),
            LineData(; x = VectorTitledData(; vector = [0, 90]), y = VectorTitledData(; vector = [50, 0])),
        ],
    )

    nested_test("same_scale") do
        graph.configuration.same_scale = true
        test_html(graph, "lines.same_scale.html")
        return nothing
    end

    nested_test("flip_graph_axes") do
        x, y = graph.data.lines[1].x, graph.data.lines[1].y
        flipped = flip_graph_axes(graph)
        @test flipped.data.lines[1].x === y
        @test flipped.data.lines[1].y === x
        @test flip_graph_axes!(graph) === graph
        @test graph.data.lines[1].x === y
        @test graph.data.lines[1].y === x
    end

    nested_test("()") do
        test_html(graph, "lines.html")
        return nothing
    end

    nested_test("log") do
        for (log_name, log_base) in (("log10", Log10Base), ("log2", Log2Base))
            nested_test(log_name) do
                graph.configuration.x_axis.scale.log_base = log_base
                graph.configuration.x_axis.scale.log_regularization = 1
                graph.configuration.y_axis.scale.log_base = log_base
                graph.configuration.y_axis.scale.log_regularization = 1

                nested_test("()") do
                    test_html(graph, "lines.$(log_name).html")
                    return nothing
                end

                nested_test("fill") do
                    graph.configuration.line.is_filled = true
                    test_html(graph, "lines.$(log_name).fill.html")
                    return nothing
                end
            end
        end
    end

    nested_test("fields") do
        fields = line_part_fields(graph; index = 2).x
        @test fields.data.values === graph.data.lines[2].x
        @test fields.data.entities === graph.data.lines[2].points
        @test fields.configuration.axis === graph.configuration.x_axis

        fields = line_part_fields(graph; index = 2).y
        @test fields.data.values === graph.data.lines[2].y
        @test fields.data.entities === graph.data.lines[2].points
        @test fields.configuration.axis === graph.configuration.y_axis

        line = LineData(; name = "Baz")
        part = add_line!(graph, line)
        @test part.index == 3
        @test part.data === line
        @test graph.data.lines[3] === line
        @test part.x.data.values === line.x
        @test part.y.data.values === line.y

        part = add_line!(graph)
        @test part.index == 4
        part.data.x.vector = [0, 1]
        @test graph.data.lines[4].x.vector == [0, 1]
        return nothing
    end

    nested_test("part") do
        part = line_part_fields(graph; index = 2)
        @test part.graph === graph
        @test part.data === graph.data.lines[2]
        @test part.index == 2

        # The entities are offered as `entities` whatever the part calls them.
        @test part.entities === graph.data.lines[2].points
        @test part.points === graph.data.lines[2].points

        # A line shows its values in two roles, each along its own axis.
        @test part.x.data.values === graph.data.lines[2].x
        @test part.x.data.entities === graph.data.lines[2].points
        @test part.x.configuration.axis === graph.configuration.x_axis
        @test part.y.data.values === graph.data.lines[2].y
        @test part.y.configuration.axis === graph.configuration.y_axis

        part.name = "Foo"
        part.width = 4
        @test graph.data.lines[2].name == "Foo"
        @test graph.data.lines[2].width == 4

        @test_throws chomp("""
                           ArgumentError: can't set the x role of a PartFields
                           set its .data.x instead
                           """) part.x = 1
        return nothing
    end

    nested_test("legend") do
        graph.configuration.legend.show = true
        graph.data.lines[1].name = "Foo"
        graph.data.lines[2].name = "Bar"
        test_html(graph, "lines.legend.html")
        return nothing
    end

    nested_test("nothing") do
        graph.data.lines[1].name = "Foo"
        graph.data.lines[2].color = "red"
        graph.data.lines[1].width = 4
        graph.data.lines[2].style = DotLine
        graph.data.lines[2].points_size = 8
        graph.data.lines[1].points_color = "blue"
        test_html(graph, "lines.nothing.html")
        return nothing
    end

    nested_test("hovers") do
        nested_test("points") do
            graph.data.lines[1].points.hover_lines = [["A: $(index)" for index in 1:11]]
            graph.data.lines[2].points.hover_lines = [["B: 1", "B: 2"]]
            test_html(graph, "lines.hovers.points.html")
            return nothing
        end

        nested_test("lines") do
            graph.data.lines[1].hover = "Foo"
            graph.data.lines[2].hover = "Bar"
            test_html(graph, "lines.hovers.lines.html")
            return nothing
        end

        nested_test("both") do
            graph.data.lines[1].points.hover_lines = [["A: $(index)" for index in 1:11]]
            graph.data.lines[1].hover = "Foo"
            graph.data.lines[2].hover = "Bar"
            test_html(graph, "lines.hovers.both.html")
            return nothing
        end

        nested_test("repeated") do
            graph.data.lines[1].points.hover_lines = [[index == 1 ? "Foo" : "A: $(index)" for index in 1:11]]
            graph.data.lines[1].hover = "Foo"
            test_html(graph, "lines.hovers.repeated.html")
            return nothing
        end
    end

    nested_test("mask") do
        nested_test("points") do
            graph.data.lines[1].points.mask = [true, true, true, true, true, true, false, false, false, false, false]

            nested_test("()") do
                test_html(graph, "lines.mask.points.html")
                return nothing
            end

            nested_test("!hidden") do
                graph.configuration.x_axis.scale.include_hidden = false
                graph.configuration.y_axis.scale.include_hidden = false
                test_html(graph, "lines.mask.points.!hidden.html")
                return nothing
            end
        end

        nested_test("lines") do
            graph.data.lines[2].is_shown = false
            test_html(graph, "lines.mask.lines.html")
            return nothing
        end

        nested_test("stacked") do
            graph.configuration.stacking = StackValues
            graph.configuration.line.is_filled = true
            graph.data.lines[1].is_shown = false
            test_html(graph, "lines.mask.stacked.html")
            return nothing
        end
    end

    # The markers of the points extend past the plot's border, into the margins which hold them.
    nested_test("points") do
        graph.configuration.show_points = true

        nested_test("()") do
            test_html(graph, "lines.points.html")
            return nothing
        end

        # Plotly stacks the values, so the markers may be anywhere along the y axis.
        nested_test("stacked") do
            graph.configuration.stacking = StackValues
            test_html(graph, "lines.points.stacked.html")
            return nothing
        end
    end

    nested_test("fill") do
        graph.configuration.line.is_filled = true

        nested_test("()") do
            test_html(graph, "lines.fill.html")
            return nothing
        end

        nested_test("priorities") do
            graph.data.order = [2, 1]
            test_html(graph, "lines.fill.priorities.html")
            return nothing
        end
    end

    nested_test("stacking") do
        nested_test("values") do
            graph.configuration.stacking = StackValues

            nested_test("()") do
                test_html(graph, "lines.values.html")
                return nothing
            end

            nested_test("fill") do
                graph.configuration.line.is_filled = true
                test_html(graph, "lines.values.fill.html")
                return nothing
            end
        end

        nested_test("fractions") do
            graph.configuration.stacking = StackFractions

            nested_test("()") do
                test_html(graph, "lines.fractions.html")
                return nothing
            end

            nested_test("fill") do
                graph.configuration.line.is_filled = true
                test_html(graph, "lines.fractions.fill.html")
                return nothing
            end

            nested_test("percent") do
                graph.configuration.y_axis.scale.percent = true
                test_html(graph, "lines.fractions.percent.html")
                return nothing
            end
        end
    end
end
