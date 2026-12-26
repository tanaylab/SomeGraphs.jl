nested_test("points") do
    graph = points_graph(;
        x = VectorValuesData(; vector = collect(0:10) .* 10),
        y = VectorValuesData(; vector = collect(0:10) .^ 2),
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

    # Angles are counterclockwise from the right; points are in pixels from the top left of a 200 x 100 plot area.
    nested_test("label_angles") do
        function angle(
            direction::LabelDirection;
            point_x::Real,
            point_y::Real,
            plot_width::Real,
            plot_height::Real,
        )::Float64
            return SomeGraphs.Scatters.label_direction_angle(
                some_graphs_value(direction);
                point_x,
                point_y,
                plot_width,
                plot_height,
            )
        end
        plot_size = (; plot_width = 200, plot_height = 100)

        @test angle(AnyDirection; point_x = 10, point_y = 10, plot_size...) == 90
        @test angle(UpDirection; point_x = 10, point_y = 10, plot_size...) == 90
        @test angle(DownLeftDirection; point_x = 10, point_y = 10, plot_size...) == -135
        @test angle(LeftDirection; point_x = 10, point_y = 10, plot_size...) == 180

        @test angle(AwayFromCenterDirection; point_x = 150, point_y = 50, plot_size...) == 0
        @test angle(TowardsCenterDirection; point_x = 150, point_y = 50, plot_size...) == 180
        @test angle(AwayFromCenterDirection; point_x = 100, point_y = 50, plot_size...) == 90

        # The top left corner is above the rising diagonal; away from it is perpendicular to it, up and left.
        @test angle(AwayFromRisingDiagonalDirection; point_x = 0, point_y = 0, plot_size...) ==
              atan(200, -100) * 180 / pi
        @test angle(TowardsRisingDiagonalDirection; point_x = 0, point_y = 0, plot_size...) ==
              atan(-200, 100) * 180 / pi
        @test angle(AwayFromRisingDiagonalDirection; point_x = 100, point_y = 50, plot_size...) == 90

        @test angle(AwayFromFallingDiagonalDirection; point_x = 200, point_y = 0, plot_size...) ==
              atan(200, 100) * 180 / pi
        @test angle(TowardsFallingDiagonalDirection; point_x = 0, point_y = 100, plot_size...) ==
              atan(200, 100) * 180 / pi
        @test angle(AwayFromFallingDiagonalDirection; point_x = 100, point_y = 50, plot_size...) == 90

        @test angle(AwayFromTopLeftDirection; point_x = 50, point_y = 50, plot_size...) == -45
        @test angle(TowardsTopLeftDirection; point_x = 50, point_y = 50, plot_size...) == 135
        @test angle(AwayFromTopRightDirection; point_x = 150, point_y = 50, plot_size...) == -135
        @test angle(AwayFromBottomLeftDirection; point_x = 50, point_y = 50, plot_size...) == 45
        @test angle(AwayFromBottomRightDirection; point_x = 150, point_y = 50, plot_size...) == 135
        @test angle(TowardsBottomRightDirection; point_x = 200, point_y = 100, plot_size...) == 90
    end

    # Boxes Plotly drew in Kaleido: "Foxa2" at 12 px is 36 x 16 with a padding and a border of 1, and "WWWWWW" at 20 px
    # is 125 x 20 with neither. With a border of 1 and no padding, a bold "AVATAR" at 20 px is 78 x 22, an italic "WAVE"
    # at 12 px is 34 x 14, and a bold italic "Type groups" at 12 px is 63 x 14.
    nested_test("label_box_size") do
        label_box_size = SomeGraphs.Scatters.label_box_size
        @test label_box_size(
            "Foxa2";
            font = some_graphs_value(FontConfiguration(; size = 12)),
            borderpad = 1,
            borderwidth = 1,
        ) == (36, 16)
        @test label_box_size(
            "WWWWWW";
            font = some_graphs_value(FontConfiguration(; size = 20)),
            borderpad = 0,
            borderwidth = 0,
        ) == (125, 20)
        @test label_box_size(
            "AVATAR";
            font = some_graphs_value(FontConfiguration(; size = 20, is_bold = true)),
            borderpad = 0,
            borderwidth = 1,
        ) == (78, 22)
        @test label_box_size(
            "WAVE";
            font = some_graphs_value(FontConfiguration(; size = 12, is_italic = true)),
            borderpad = 0,
            borderwidth = 1,
        ) == (34, 14)
        @test label_box_size(
            "Type groups";
            font = some_graphs_value(FontConfiguration(; size = 12, is_bold = true, is_italic = true)),
            borderpad = 0,
            borderwidth = 1,
        ) == (63, 14)
    end

    # An axis without a domain covers all the pixels of its side of the plot area, and one with a domain covers its
    # part.
    nested_test("domain_pixels") do
        @test SomeGraphs.Scatters.domain_pixels(Float32(400), nothing) == 400
        @test SomeGraphs.Scatters.domain_pixels(Float32(400), Float32[0.25, 0.75]) == 200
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
            labeled_indices =
                [index for (index, direction) in enumerate(graph.data.points.label_directions) if direction !== nothing]
            hover_per_point = entities_hovers(
                some_graphs_value(graph.data.points.entities);
                names_title = graph.configuration.points_title,
            )
            labels = filter(annotation -> haskey(annotation, :hovertext), graph_to_figure(graph).layout[:annotations])
            @test [label[:hovertext] for label in labels] == hover_per_point[labeled_indices]
            @test [label[:hoverlabel][:bgcolor] for label in labels] == [label[:font][:color] for label in labels]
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
                graph.data.x = VectorValuesData(; vector = fill(50, 11))
                test_html(graph, "points.labels.same_scale.flat.html")
                return nothing
            end

            # An image is drawn at its final size, so with explicit ranges it is laid out (labels included) as if that
            # size were given.
            nested_test("image") do
                graph.configuration.x_axis.scale.minimum = 0
                graph.configuration.x_axis.scale.maximum = 100
                graph.configuration.y_axis.scale.minimum = 0
                graph.configuration.y_axis.scale.maximum = 100
                unsized_layout = graph_to_figure(graph; kind = StaticFigure).layout
                graph.configuration.figure.size.width = graph.sizes.figure.width
                graph.configuration.figure.size.height = graph.sizes.figure.height
                sized_layout = graph_to_figure(graph; kind = StaticFigure).layout
                @test unsized_layout[:xaxis][:domain][2] < 1
                for key in (:xaxis, :yaxis, :annotations)
                    @test unsized_layout[key] == sized_layout[key]
                end
                return nothing
            end
        end

        # The script places the labels again for the plot area as Plotly draws it: at the size SomeGraphs laid out, it
        # moves nothing, and at another size it moves the labels' annotations. These regular labels move at twice the
        # width (bold ones happen to keep their places there).
        nested_test("script") do
            graph.configuration.labels.font = FontConfiguration(; size = 12)
            graph.data.points.label_directions[5] = AnyDirection
            figure_json = graph_to_json(graph; kind = ScriptedFigure)
            layout = JSON.parse(figure_json)["layout"]
            meta = layout["meta"]["some_graphs_labels"]
            @test meta["direction_per_label"] == [
                "AwayFromRisingDiagonalDirection",
                "AwayFromRisingDiagonalDirection",
                "AnyDirection",
                "DownRightDirection",
                "AwayFromRisingDiagonalDirection",
            ]
            @test meta["has_line"]
            margin = layout["margin"]
            plot_width = 500 - margin["l"] - margin["r"]
            plot_height = 400 - margin["t"] - margin["b"]
            x_range = layout["xaxis"]["range"]
            y_range = layout["yaxis"]["range"]
            program = """
                $(SOME_GRAPHS_SCRIPT)
                const figure = $(figure_json);
                const [x_minimum, x_maximum] = [$(x_range[1]), $(x_range[2])];
                const [y_minimum, y_maximum] = [$(y_range[1]), $(y_range[2])];
                function placed_updates(scale) {
                  const width = $(plot_width) * scale;
                  const height = $(plot_height);
                  const graph = {
                    data: figure.data,
                    layout: figure.layout,
                    on: () => {},
                    _fullLayout: {
                      xaxis: {
                        _length: width,
                        range: [x_minimum, x_maximum],
                        l2p: (value) => ((value - x_minimum) / (x_maximum - x_minimum)) * width,
                      },
                      yaxis: {
                        _length: height,
                        range: [y_minimum, y_maximum],
                        l2p: (value) => ((y_maximum - value) / (y_maximum - y_minimum)) * height,
                      },
                    },
                  };
                  const updates = [];
                  $(RECORD_RELAYOUT_SCRIPT)
                  const plotly = { relayout: (graph, update) => record_relayout(updates, update) };
                  some_graphs_keep_point_labels(graph, plotly);
                  return updates;
                }
                console.log(JSON.stringify([placed_updates(1), placed_updates(2)]));
                """
            same_updates, wider_updates = JSON.parse(read(`$(NodeJS_22_jll.node()) -e $(program)`, String))
            @test same_updates == []
            @test length(wider_updates) == 1
            first_annotation = meta["first_annotation"]
            label_keys = Set(
                "annotations[$(index)].$(field)" for index in first_annotation:(first_annotation + 4) for
                field in ("ax", "ay")
            )
            @test !isempty(keys(only(wider_updates)))
            @test all(key in label_keys for key in keys(only(wider_updates)))
            return nothing
        end

        # The script shows each label only while its point's trace is shown (a legend click hides a trace), without
        # placing the labels again. It places them again only for a new figure, or for another data area (its size or
        # its ranges).
        nested_test("hidden") do
            graph.configuration.points.colors.palette = Dict("Foo" => "red", "Bar" => "green")
            graph.data.points.colors.vector =
                ["Foo", "Bar", "Bar", "Foo", "Foo", "Bar", "Foo", "Bar", "Bar", "Bar", "Foo"]
            figure_json = graph_to_json(graph; kind = ScriptedFigure)
            layout = JSON.parse(figure_json)["layout"]
            meta = layout["meta"]["some_graphs_labels"]
            trace_per_label = meta["trace_per_label"]
            @test trace_per_label[1] == trace_per_label[3] == trace_per_label[5]
            @test trace_per_label[2] == trace_per_label[4] != trace_per_label[1]
            hidden_trace = trace_per_label[2]
            margin = layout["margin"]
            plot_width = 500 - margin["l"] - margin["r"]
            plot_height = 400 - margin["t"] - margin["b"]
            x_range = layout["xaxis"]["range"]
            y_range = layout["yaxis"]["range"]
            program = """
                $(SOME_GRAPHS_SCRIPT)
                const figure = $(figure_json);
                const [x_minimum, x_maximum] = [$(x_range[1]), $(x_range[2])];
                const [y_minimum, y_maximum] = [$(y_range[1]), $(y_range[2])];
                let n_placements = 0;
                const counted_place_point_labels = some_graphs_place_point_labels;
                some_graphs_place_point_labels = (inputs) => {
                  n_placements += 1;
                  return counted_place_point_labels(inputs);
                };
                const x_axis = { _length: $(plot_width), range: [x_minimum, x_maximum] };
                x_axis.l2p = (value) =>
                  ((value - x_axis.range[0]) / (x_axis.range[1] - x_axis.range[0])) * x_axis._length;
                const y_axis = { _length: $(plot_height), range: [y_minimum, y_maximum] };
                y_axis.l2p = (value) =>
                  ((y_axis.range[1] - value) / (y_axis.range[1] - y_axis.range[0])) * y_axis._length;
                const graph = {
                  data: figure.data,
                  layout: figure.layout,
                  on: () => {},
                  _fullLayout: { xaxis: x_axis, yaxis: y_axis },
                };
                const steps = [];
                function step() {
                  const updates = [];
                  $(RECORD_RELAYOUT_SCRIPT)
                  const plotly = { relayout: (graph, update) => record_relayout(updates, update) };
                  some_graphs_place_labels(graph, plotly);
                  steps.push([n_placements, updates]);
                  return updates;
                }
                step();
                figure.data[$(hidden_trace)].visible = "legendonly";
                for (const [path, value] of Object.entries(step()[0])) {
                  figure.layout.annotations[Number(path.match(/[0-9]+/)[0])].visible = value;
                }
                figure.data[$(hidden_trace)].visible = true;
                step();
                x_axis.range = [x_minimum, (x_minimum + x_maximum) / 2];
                step();
                x_axis._length = $(plot_width) * 2;
                step();
                const labels_meta = Object.assign({}, graph.layout.meta.some_graphs_labels);
                graph.layout = Object.assign({}, graph.layout, {
                  meta: Object.assign({}, graph.layout.meta, { some_graphs_labels: labels_meta }),
                });
                step();
                console.log(JSON.stringify(steps));
                """
            steps = JSON.parse(read(`$(NodeJS_22_jll.node()) -e $(program)`, String))
            first_annotation = meta["first_annotation"]
            # Placed once at first, then skipped while hiding and showing, then placed again for a zoom, a resize, and
            # a new figure.
            @test [step[1] for step in steps] == [1, 1, 1, 2, 3, 4]
            @test steps[1][2] == []
            @test steps[2][2] == [
                Dict(
                    "annotations[$(first_annotation + 1)].visible" => false,
                    "annotations[$(first_annotation + 3)].visible" => false,
                ),
            ]
            @test steps[3][2] == [
                Dict(
                    "annotations[$(first_annotation + 1)].visible" => true,
                    "annotations[$(first_annotation + 3)].visible" => true,
                ),
            ]
            return nothing
        end

        # The script's placement gives the same offsets as SomeGraphs' for the same inputs, for every direction.
        nested_test("parity") do
            directions = collect(instances(LabelDirection))
            n_labels = length(directions)
            plot_width = 300.0
            plot_height = 240.0
            # A crowd near the middle, and a few points at the edges and corners.
            x_per_label = vcat([150 + 40 * sin(1.7 * index) for index in 1:(n_labels - 4)], [2.0, 298.0, 150.0, 5.0])
            y_per_label = vcat([120 + 30 * cos(2.3 * index) for index in 1:(n_labels - 4)], [3.0, 120.0, 238.0, 236.0])
            angle_per_label = [
                SomeGraphs.Scatters.label_direction_angle(
                    some_graphs_value(direction);
                    point_x,
                    point_y,
                    plot_width,
                    plot_height,
                ) for (direction, point_x, point_y) in zip(directions, x_per_label, y_per_label)
            ]
            turn_cost_per_label = Float64[
                if direction == AnyDirection
                    SomeGraphs.Scatters.LABEL_ANY_TURN_COST
                else
                    SomeGraphs.Scatters.LABEL_TURN_COST
                end for direction in directions
            ]
            inputs = Dict(
                "x_per_label" => x_per_label,
                "y_per_label" => y_per_label,
                "turn_cost_per_label" => turn_cost_per_label,
                "width_per_label" => [20.0 + 3 * mod(index, 7) for index in 1:n_labels],
                "height_per_label" => fill(14.0, n_labels),
                "standoff_per_label" => fill(6.5, n_labels),
                "x_per_marker" => vcat(x_per_label, [150 + 60 * sin(0.9 * index) for index in 1:40]),
                "y_per_marker" => vcat(y_per_label, [120 + 50 * cos(1.3 * index) for index in 1:40]),
                "radius_per_marker" => fill(6.5, n_labels + 40),
                "plot_width" => plot_width,
                "plot_height" => plot_height,
            )
            program = """
                $(SOME_GRAPHS_SCRIPT)
                const inputs = $(JSON.json(inputs));
                const directions = $(JSON.json(string.(directions)));
                inputs.angle_per_label = directions.map((direction, index) =>
                  some_graphs_label_direction_angle(
                    direction,
                    inputs.x_per_label[index],
                    inputs.y_per_label[index],
                    inputs.plot_width,
                    inputs.plot_height,
                  ),
                );
                console.log(JSON.stringify([inputs.angle_per_label, some_graphs_place_point_labels(inputs)]));
                """
            javascript_angles, (javascript_ax, javascript_ay) =
                JSON.parse(read(`$(NodeJS_22_jll.node()) -e $(program)`, String))
            @test javascript_angles == angle_per_label
            julia_ax, julia_ay = SomeGraphs.Scatters.place_point_labels(;
                x_per_label,
                y_per_label,
                angle_per_label,
                turn_cost_per_label,
                width_per_label = inputs["width_per_label"],
                height_per_label = inputs["height_per_label"],
                standoff_per_label = inputs["standoff_per_label"],
                x_per_marker = inputs["x_per_marker"],
                y_per_marker = inputs["y_per_marker"],
                radius_per_marker = inputs["radius_per_marker"],
                plot_width,
                plot_height,
            )
            @test javascript_ax == julia_ax
            @test javascript_ay == julia_ay
            return nothing
        end
    end

    # Each label is 20 x 10 pixels, with a standoff of 5 pixels, in a 200 x 200 plot area.
    nested_test("label_placement") do
        function place(;
            x_per_label::AbstractVector{<:Real},
            y_per_label::AbstractVector{<:Real},
            angle_per_label::AbstractVector{<:Real},
            turn_cost::Real = SomeGraphs.Scatters.LABEL_TURN_COST,
            x_per_marker::AbstractVector{<:Real} = Float64[],
            y_per_marker::AbstractVector{<:Real} = Float64[],
            radius_per_marker::AbstractVector{<:Real} = Float64[],
        )::Tuple{Vector{Int32}, Vector{Int32}}
            n_labels = length(x_per_label)
            return SomeGraphs.Scatters.place_point_labels(;
                x_per_label,
                y_per_label,
                angle_per_label,
                turn_cost_per_label = fill(turn_cost, n_labels),
                width_per_label = fill(20, n_labels),
                height_per_label = fill(10, n_labels),
                standoff_per_label = fill(5, n_labels),
                x_per_marker,
                y_per_marker,
                radius_per_marker,
                plot_width = 200,
                plot_height = 200,
            )
        end

        # The box of each label, as (left, top, right, bottom).
        function boxes(
            x_per_label::AbstractVector{<:Real},
            y_per_label::AbstractVector{<:Real},
            placement::Tuple{Vector{Int32}, Vector{Int32}},
        )::Vector{NTuple{4, Float64}}
            ax_per_label, ay_per_label = placement
            return [
                (x + ax - 10.0, y + ay - 5.0, x + ax + 10.0, y + ay + 5.0) for
                (x, y, ax, ay) in zip(x_per_label, y_per_label, ax_per_label, ay_per_label)
            ]
        end

        # The shortest line, in the label's direction: 5 for the standoff, 10 for the line, and half the box.
        nested_test("alone") do
            @test place(; x_per_label = [100], y_per_label = [100], angle_per_label = [90]) == ([0], [-20])
            @test place(; x_per_label = [100], y_per_label = [100], angle_per_label = [0]) == ([25], [0])
        end

        nested_test("marker") do
            placement = place(;
                x_per_label = [100],
                y_per_label = [100],
                angle_per_label = [90],
                x_per_marker = [100, 100],
                y_per_marker = [100, 80],
                radius_per_marker = [4, 8],
            )
            left, top, right, bottom = boxes([100], [100], placement)[1]
            @test !(left < 108 && 92 < right && top < 88 && 72 < bottom)
            @test placement[2][1] < 0
        end

        # Two markers are on the sides of the shortest place above the point. Going up, the label stays above on a
        # longer line. Going any direction, turning far aside is cheaper than the longer line.
        nested_test("any") do
            markers = (; x_per_marker = [93, 107], y_per_marker = [80, 80], radius_per_marker = [3, 3])
            @test place(; x_per_label = [100], y_per_label = [100], angle_per_label = [90], markers...) == ([0], [-30])
            @test place(;
                x_per_label = [100],
                y_per_label = [100],
                angle_per_label = [90],
                turn_cost = SomeGraphs.Scatters.LABEL_ANY_TURN_COST,
                markers...,
            ) == ([23], [-14])
        end

        # A segment of no length is over a circle if its point is.
        nested_test("point_segment") do
            @test SomeGraphs.Scatters.is_segment_over_circle(0, 0, 0, 0, 1, 0, 2)
            @test !SomeGraphs.Scatters.is_segment_over_circle(0, 0, 0, 0, 3, 0, 2)
        end

        # The label's own marker is computed apart from its point, so it may be a hair off. It still doesn't count.
        nested_test("own") do
            @test place(;
                x_per_label = [100],
                y_per_label = [100],
                angle_per_label = [90],
                x_per_marker = [100],
                y_per_marker = [99.999999],
                radius_per_marker = [5],
            ) == ([0], [-20])
        end

        nested_test("edge") do
            placement = place(; x_per_label = [100], y_per_label = [5], angle_per_label = [90])
            left, top, right, bottom = boxes([100], [5], placement)[1]
            @test 0 <= left && 0 <= top && right <= 200 && bottom <= 200
        end

        nested_test("crowd") do
            x_per_label = [90, 95, 100, 105, 110, 95, 100, 105]
            y_per_label = [100, 95, 90, 95, 100, 105, 110, 105]
            angle_per_label = [
                SomeGraphs.Scatters.label_direction_angle(
                    some_graphs_value(AwayFromCenterDirection);
                    point_x = x,
                    point_y = y,
                    plot_width = 200,
                    plot_height = 200,
                ) for (x, y) in zip(x_per_label, y_per_label)
            ]
            placement = place(;
                x_per_label,
                y_per_label,
                angle_per_label,
                x_per_marker = x_per_label,
                y_per_marker = y_per_label,
                radius_per_marker = fill(3, 8),
            )
            @test place(;
                x_per_label,
                y_per_label,
                angle_per_label,
                x_per_marker = x_per_label,
                y_per_marker = y_per_label,
                radius_per_marker = fill(3, 8),
            ) == placement

            label_boxes = boxes(x_per_label, y_per_label, placement)
            for (first_index, (first_left, first_top, first_right, first_bottom)) in enumerate(label_boxes)
                @test 0 <= first_left && 0 <= first_top && first_right <= 200 && first_bottom <= 200
                for (second_left, second_top, second_right, second_bottom) in label_boxes[(first_index + 1):end]
                    @test !(
                        first_left < second_right &&
                        second_left < first_right &&
                        first_top < second_bottom &&
                        second_top < first_bottom
                    )
                end
            end
        end
    end

    nested_test("invalid") do
        context = ValidationContext(["graph"])

        nested_test("!mask") do
            graph.data.points.entities.mask = fill(false, 11)
            @test_throws "ArgumentError: all entries hidden by graph.data.points.entities.mask" validate(context, graph)
        end

        nested_test("~ticks_font") do
            graph.configuration.x_axis.show_ticks = false
            graph.configuration.x_axis.ticks_font.size = 20
            @test_throws chomp("""
                               ArgumentError: no effect for specified graph.configuration.x_axis.ticks_font.size
                               for graph.configuration.x_axis.show_ticks: false
                               """) validate(context, graph)
        end

        nested_test("~grid_color") do
            graph.configuration.y_axis.show_grid = false
            graph.configuration.y_axis.grid_color = "red"
            @test_throws chomp("""
                               ArgumentError: no effect for specified graph.configuration.y_axis.grid_color
                               for graph.configuration.y_axis.show_grid: false
                               """) validate(context, graph)
        end

        nested_test("labels") do
            nested_test("!names") do
                graph.data.points.label_directions = vcat([UpDirection], fill(nothing, 10))
                @test_throws chomp("""
                                   ArgumentError: can't specify graph.data.points.label_directions
                                   w/o graph.data.points.entities.names
                                   """) validate(context, graph)
            end

            nested_test("~length") do
                graph.data.points.label_directions = [UpDirection]
                @test_throws chomp("""
                                   ArgumentError: invalid length of graph.data.points.label_directions: 1
                                   is different from length of graph.data.x.vector: 11
                                   """) validate(context, graph)
            end

            nested_test("!font_size") do
                graph.configuration.labels.font.size = 0
                @test_throws chomp("""
                                   ArgumentError: too low graph.configuration.labels.font.size: 0
                                   is not above: 0
                                   """) validate(context, graph)
            end

            nested_test("!color") do
                graph.configuration.labels.background_color = "Oobleck"
                @test_throws "ArgumentError: invalid graph.configuration.labels.background_color: Oobleck" validate(
                    context,
                    graph,
                )
            end

            nested_test("!style") do
                graph.configuration.labels.line.style = DashLine
                @test_throws "ArgumentError: unsupported graph.configuration.labels.line.style: DashLine" validate(
                    context,
                    graph,
                )
            end

            nested_test("!is_filled") do
                graph.configuration.labels.border.is_filled = true
                @test_throws "ArgumentError: can't specify graph.configuration.labels.border.is_filled" validate(
                    context,
                    graph,
                )
            end
        end

        nested_test("same_scale") do
            graph.configuration.same_scale = true

            nested_test("log_base") do
                graph.configuration.x_axis.scale.log_base = Log10Base
                @test_throws "ArgumentError: same_scale requires " *
                             "graph.configuration.(x_axis.scale.log_base == y_axis.scale.log_base)" validate(
                    context,
                    graph,
                )
            end

            nested_test("percent") do
                graph.configuration.y_axis.scale.percent = true
                @test_throws "ArgumentError: same_scale requires " *
                             "graph.configuration.(x_axis.scale.percent == y_axis.scale.percent)" validate(
                    context,
                    graph,
                )
            end
        end

        nested_test("outline") do
            graph.configuration.points.outline_width = -1
            @test_throws chomp("""
                               ArgumentError: too low graph.configuration.points.outline_width: -1.0
                               is not at least: 0
                               """) validate(context, graph)

            graph.configuration.points.outline_width = 1
            graph.configuration.points.outline_color = "Oobleck"
            @test_throws "ArgumentError: invalid graph.configuration.points.outline_color: Oobleck" validate(
                context,
                graph,
            )
        end

        nested_test("!values") do
            graph.data.x.vector = nothing
            @test_throws "ArgumentError: must specify graph.data.x.vector" validate(context, graph)
        end

        nested_test("~values") do
            graph.data.points.sizes.vector = ["a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k"]
            @test_throws "ArgumentError: non-numeric graph.data.points.sizes.vector" validate(context, graph)
        end

        nested_test("!sizes") do
            graph.configuration.points.sizes.legend.show = true
            @test_throws chomp("""
                               ArgumentError: must specify graph.data.points.sizes.vector
                               for graph.configuration.points.sizes.legend.show
                               """) validate(context, graph)
        end

        nested_test("finite") do
            nested_test("x") do
                graph.data.x.vector = Float32[0, 1, 2, 3, 4, NaN, 6, 7, 8, 9, 10]
                @test_throws "ArgumentError: non-finite graph.data.x.vector[6]: NaN" validate(context, graph)
            end

            nested_test("colors") do
                graph.data.points.colors.vector = Float32[0, 1, 2, 3, 4, 5, 6, 7, 8, 9, Inf]
                @test_throws "ArgumentError: non-finite graph.data.points.colors.vector[11]: Inf" validate(
                    context,
                    graph,
                )
            end

            nested_test("sizes") do
                graph.data.points.sizes.vector = Float32[-Inf, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
                @test_throws "ArgumentError: non-finite graph.data.points.sizes.vector[1]: -Inf" validate(
                    context,
                    graph,
                )
            end
        end

        nested_test("diagonal") do
            nested_test("log") do
                graph.configuration.x_axis.scale.log_base = Log10Base
                graph.configuration.x_axis.scale.log_regularization = 1

                nested_test("configuration") do
                    graph.configuration.diagonal_bands.middle.offset = 1
                    message =
                        "diagonal bands require " *
                        "graph.configuration.(x_axis.scale.log_base == y_axis.scale.log_base)"
                    @test_throws message validate(context, graph)
                end

                nested_test("data") do
                    graph.data.diagonal_bands.middle_offset = 1
                    message =
                        "diagonal bands require " *
                        "graph.configuration.(x_axis.scale.log_base == y_axis.scale.log_base)"
                    @test_throws message validate(context, graph)
                end
            end

            nested_test("percent") do
                graph.configuration.x_axis.scale.percent = true

                nested_test("configuration") do
                    graph.configuration.diagonal_bands.middle.offset = 1
                    message =
                        "diagonal bands require " * "graph.configuration.(x_axis.scale.percent == y_axis.scale.percent)"
                    @test_throws message validate(context, graph)
                end

                nested_test("data") do
                    graph.data.diagonal_bands.middle_offset = 1
                    message =
                        "diagonal bands require " * "graph.configuration.(x_axis.scale.percent == y_axis.scale.percent)"
                    @test_throws message validate(context, graph)
                end
            end
        end

        nested_test("continuous") do
            nested_test("explicit") do
                graph.configuration.edges.colors.palette = [0 => "red", 1 => "blue"]
                @test_throws "continuous colors for edges are not implemented" validate(context, graph)
            end

            nested_test("named") do
                graph.configuration.edges.colors.palette = "Viridis"
                @test_throws "continuous colors for edges are not implemented" validate(context, graph)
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
        @test hover_lines_texts(some_graphs_value(points_colors_vector_fields(graph).data.entities.hover_lines)) ==
              "X: " .* string.(1:11)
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

    # The size of the data area may be given instead of the figure's, which then holds it beside the margins.
    nested_test("data_size") do
        graph.configuration.figure.data_size.width = 300
        graph.configuration.figure.data_size.height = 200
        sizes = graph.sizes
        @test (sizes.data.width, sizes.data.height) == (300, 200)
        @test some_graphs_value(sizes.data) == some_graphs_value(sizes.plot)
        return nothing
    end

    # The plot spans exactly the range of the values.
    nested_test("range") do
        @test graph.fig.layout[:xaxis][:range] == [0, 100]
        @test graph.fig.layout[:yaxis][:range] == [0, 100]
        return nothing
    end

    # The markers at the ends of the range extend past the plot's border, into the margins which hold them.
    nested_test("markers") do
        top_of_small_markers = graph.sizes.plot.top
        graph.configuration.points.sizes.fixed = 40
        @test graph.fig.layout[:yaxis][:range] == [0, 100]
        @test graph.sizes.plot.top >= top_of_small_markers + 14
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

            nested_test("()") do
                @test graph.fig.layout[:xaxis][:position] == 0.5
                test_html(graph, "points.position.zero.html")
                return nothing
            end

            # A zoom or a pan moves the ranges, so the script keeps each axis line at its value, or at the nearest edge
            # of the plot area while the value is out of view.
            nested_test("follow") do
                figure_json = graph_to_json(graph; kind = ScriptedFigure)
                @test JSON.parse(figure_json)["layout"]["meta"]["some_graphs_axis_lines"] ==
                      Dict("xaxis" => 0.0, "yaxis" => 0.0)
                program = """
                    $(SOME_GRAPHS_SCRIPT)
                    const figure = $(figure_json);
                    const handlers = [];
                    const graph = {
                      data: figure.data,
                      layout: figure.layout,
                      on: (event, handler) => {
                        if (event !== "plotly_doubleclick") {
                          handlers.push(handler);
                        }
                      },
                      _fullLayout: {
                        xaxis: { range: [0, 100], domain: [0, 1] },
                        yaxis: { range: [-20, 30], domain: [0, 1] },
                      },
                    };
                    const updates = [];
                    $(RECORD_RELAYOUT_SCRIPT)
                    const plotly = {
                      relayout: (graph, update) => record_relayout(updates, update),
                      update: () => {},
                      restyle: () => {},
                    };
                    some_graphs_attach(graph, plotly);
                    graph._fullLayout.yaxis.range = [15, 40];
                    handlers.forEach((handler) => handler());
                    console.log(JSON.stringify(updates));
                    """
                updates = JSON.parse(read(`$(NodeJS_22_jll.node()) -e $(program)`, String))
                @test length(updates) == 2
                @test isapprox(updates[1]["xaxis.position"], 0.4)
                @test updates[2]["xaxis.position"] == 0
                @test !haskey(updates[1], "yaxis.position")
                return nothing
            end

            # The drag boxes which Plotly lays beside an axis line over the plot area take no pointer events, so a
            # zoom, pan or selection may start anywhere in the plot area. Drag boxes beside the plot area are left
            # alone, and so are the drag boxes Plotly itself disabled (of a fixed axis). The corners of a subplot which
            # shares an axis with another take no pointer events, and those of a subplot alone are left alone. The drag
            # boxes of a twin axis take no pointer events, and the twin follows the range of the axis it overlays, once.
            nested_test("drag_boxes") do
                figure_json = graph_to_json(graph; kind = ScriptedFigure)
                program = """
                    $(SOME_GRAPHS_SCRIPT)
                    const figure = $(figure_json);
                    const handlers = [];
                    const box = (left, top, width, height) =>
                      ({ left, top, right: left + width, bottom: top + height });
                    const element = (rectangle) =>
                      ({ style: {}, rectangle, getBoundingClientRect() { return this.rectangle; } });
                    const plot_area = element(box(40, 20, 400, 300));
                    const inner_drag_box = element(box(60, 160, 380, 20));
                    const edge_drag_box = element(box(40, 320, 400, 20));
                    const fixed_drag_box = { ...element(box(0, 20, 40, 300)), onmousedown: null };
                    fixed_drag_box.style.pointerEvents = "none";
                    const sharing_corner = element(box(20, 0, 20, 20));
                    const lone_corner = element(box(460, 0, 20, 20));
                    const twin_drag_box = element(box(0, 20, 40, 300));
                    const subplot = (id, area, drag_boxes, corners) => ({
                      getAttribute: () => id,
                      querySelector: () => area,
                      querySelectorAll: (selector) => (selector === SOME_GRAPHS_SUBPLOT_CORNERS ? corners : drag_boxes),
                    });
                    const subplots = [
                      subplot("xy", plot_area, [inner_drag_box, edge_drag_box, fixed_drag_box], [sharing_corner]),
                      subplot("xy2", element(box(40, 340, 400, 30)), [], []),
                      subplot("x2y3", element(box(480, 20, 100, 100)), [], [lone_corner]),
                      subplot("xy4", null, [twin_drag_box], []),
                    ];
                    const relayouts = [];
                    const graph = {
                      data: figure.data,
                      layout: figure.layout,
                      on: (event, handler) => {
                        if (event !== "plotly_doubleclick") {
                          handlers.push(handler);
                        }
                      },
                      querySelectorAll: (selector) => (selector === ".draglayer > g" ? subplots : []),
                      _fullLayout: {
                        xaxis: { range: [0, 100], domain: [0, 1] },
                        yaxis: { range: [-50, 50], domain: [0, 1] },
                        yaxis4: { range: [0, 1], overlaying: "y" },
                      },
                    };
                    const full = graph._fullLayout;
                    full._plots = {
                      xy: { xaxis: full.xaxis, yaxis: full.yaxis },
                      xy2: { xaxis: full.xaxis, yaxis: { fixedrange: true } },
                      x2y3: { xaxis: {}, yaxis: {} },
                      xy4: { xaxis: full.xaxis, yaxis: full.yaxis4, mainplot: "xy" },
                    };
                    const plotly = {
                      relayout: (_graph, update) => relayouts.push(update),
                      update: () => {},
                      restyle: () => {},
                    };
                    some_graphs_attach(graph, plotly);
                    const attached =
                      [inner_drag_box, edge_drag_box, fixed_drag_box, sharing_corner, lone_corner, twin_drag_box]
                        .map((drag_box) => drag_box.style.pointerEvents);
                    inner_drag_box.rectangle = box(40, 340, 400, 20);
                    handlers.forEach((handler) => handler());
                    const twin_ranges = relayouts.filter((update) => "yaxis4.range" in update)
                      .map((update) => update["yaxis4.range"]);
                    console.log(JSON.stringify({ attached, moved: inner_drag_box.style.pointerEvents, twin_ranges }));
                    """
                result = JSON.parse(read(`$(NodeJS_22_jll.node()) -e $(program)`, String))
                @test result["attached"] == ["none", "", "none", "none", "", "none"]
                @test isempty(result["moved"])
                @test result["twin_ranges"] == [[-50, 50]]
                return nothing
            end
        end

        nested_test("value") do
            graph.configuration.x_axis.position = ValuePosition
            graph.configuration.x_axis.position_value = 25

            nested_test("()") do
                @test graph.fig.layout[:xaxis][:position] == 0.25
                test_html(graph, "points.position.value.html")
                return nothing
            end

            nested_test("~range") do
                graph.configuration.x_axis.position_value = 200
                @test_throws chomp("""
                                   ArgumentError: invalid graph.configuration.x_axis.position_value: 200.0
                                   is outside the range of the other axis
                                   """) graph.fig
            end
        end

        # A log scale can't show 0, so the line is at its minimum.
        nested_test("zero_log") do
            graph.configuration.y_axis.scale.log_base = Log10Base
            graph.configuration.y_axis.scale.log_regularization = 1
            graph.configuration.x_axis.position = ZeroPosition
            @test graph.fig.layout[:xaxis][:position] == 0
            return nothing
        end

        # With the same scale, Plotly may widen a range or shrink a domain, so the script keeps each axis line at its
        # value, and the titles at the plot area's edges.
        nested_test("same_scale") do
            graph.configuration.same_scale = true
            graph.configuration.x_axis.title = "X"
            graph.configuration.y_axis.title = "Y"
            figure_json = graph_to_json(graph; kind = ScriptedFigure)
            @test JSON.parse(figure_json)["layout"]["meta"]["some_graphs_axis_lines"] ==
                  Dict("xaxis" => 0.0, "yaxis" => 0.0)
            program = """
                $(SOME_GRAPHS_SCRIPT)
                const figure = $(figure_json);
                const graph = {
                  data: figure.data,
                  layout: figure.layout,
                  on: () => {},
                  _fullLayout: {
                    xaxis: { range: [-50, 150], domain: [0, 1] },
                    yaxis: { range: [0, 100], domain: [0.2, 1] },
                  },
                };
                const updates = [];
                $(RECORD_RELAYOUT_SCRIPT)
                const plotly = {
                  relayout: (graph, update) => record_relayout(updates, update),
                  update: () => {},
                  restyle: () => {},
                };
                some_graphs_attach(graph, plotly);
                console.log(JSON.stringify(updates));
                """
            update = only(JSON.parse(read(`$(NodeJS_22_jll.node()) -e $(program)`, String)))
            @test isapprox(update["xaxis.position"], 0.2)
            @test isapprox(update["yaxis.position"], 0.25)
            @test isapprox(update["annotations[0].y"], 0.2)
            @test isapprox(update["annotations[1].y"], 0.6)
            @test !haskey(update, "annotations[0].x")
            @test !haskey(update, "annotations[1].x")
            return nothing
        end
    end

    # A figure grown to fit its least net data area lays out its side panel for the plot's real height, as it does when
    # the figure's size is given.
    nested_test("grown") do
        graph.configuration.points.colors.palette = Dict("Foo" => "red", "Bar" => "green", "Baz" => "blue")
        graph.data.points.colors.vector = ["Foo", "Bar", "Baz", "Bar", "Foo", "Bar", "Baz", "Bar", "Foo", "Bar", "Baz"]
        graph.configuration.points.colors.legend.show = true
        graph.configuration.figure.minimal_net_data_size.height = 800
        sizes = graph.sizes
        @test sizes.figure.height > 450
        sized_graph = deepcopy(graph)
        sized_graph.configuration.figure.size.height = sizes.figure.height
        @test some_graphs_value(sized_graph.sizes.plot) == some_graphs_value(sizes.plot)
        @test graph.fig.layout[:legend] == sized_graph.fig.layout[:legend]
        return nothing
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

            # The data is drawn in a square at the data area's left, so a unit has the same length on both axes.
            sizes = graph.sizes
            @test sizes.used_data.width == sizes.used_data.height
            @test sizes.used_data.width < sizes.data.width
            @test (sizes.used_data.left, sizes.used_data.top, sizes.used_data.height) ==
                  (sizes.data.left, sizes.data.top, sizes.data.height)
            return nothing
        end

        # The part of the data area which the data is drawn in is at least the `minimal_net_data_size`. With a span of
        # X ten times that of Y, the data area must be at least 1000 by 100 pixels.
        nested_test("minimal") do
            graph.configuration.x_axis.scale.minimum = 0
            graph.configuration.x_axis.scale.maximum = 100
            graph.configuration.y_axis.scale.minimum = 0
            graph.configuration.y_axis.scale.maximum = 10

            nested_test("()") do
                graph_to_figure(graph; kind = StaticFigure)
                sizes = graph.sizes
                @test sizes.used_data.width >= 1000
                @test sizes.used_data.height >= 100
                @test sizes.minimal.width >= 1000
                return nothing
            end

            nested_test("~sized") do
                graph.configuration.figure.size.width = 900
                @test_throws "ArgumentError: too low graph.configuration.figure.size.width: 900" graph_to_figure(graph)
                return nothing
            end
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

        # In the browser, the script fits the plot area after every render. When Plotly undoes the fit (as its scale
        # constraint does after a double click resets the axes), the fit is made once, not again after every render.
        # Once the graph has settled, a render which needs the same fit (e.g. of a new figure) makes it again.
        nested_test("undone") do
            graph.configuration.x_axis.scale.minimum = 0
            graph.configuration.x_axis.scale.maximum = 100
            graph.configuration.y_axis.scale.minimum = 0
            graph.configuration.y_axis.scale.maximum = 100
            figure_json = graph_to_json(graph; kind = ScriptedFigure)
            program = """
                $(SOME_GRAPHS_SCRIPT)
                const figure = $(figure_json);
                const handlers = [];
                const graph = {
                  data: figure.data,
                  layout: figure.layout,
                  on: (_event, handler) => handlers.push(handler),
                  _fullLayout: { _size: { w: 800, h: 400 } },
                };
                const render = () => handlers.forEach((handler) => handler());
                const set = (object, path, value) => {
                  const parts = path.split(/[.[\\]]/).filter((part) => part !== "");
                  const last = parts.pop();
                  parts.reduce((each, part) => each[part], object)[last] = value;
                };
                const x_domains = [];
                let is_undoing = true;
                const plotly = {
                  relayout: (graph, update) => {
                    x_domains.push(update["xaxis.domain"]);
                    for (const [path, value] of Object.entries(update)) {
                      if (path !== "_doNotReportToPy") {
                        set(graph.layout, path, value);
                      }
                    }
                    // Like Plotly's scale constraint toward the top right, shrink the domains from their bottom left.
                    if (is_undoing) {
                      graph.layout.xaxis.domain = [0.4, update["xaxis.domain"][1]];
                      graph.layout.yaxis.domain = [0.8, update["yaxis.domain"][1]];
                    }
                    if (x_domains.length < 100) {
                      render();
                    }
                  },
                  update: () => {},
                  restyle: () => {},
                };
                some_graphs_attach(graph, plotly);
                const n_undone = x_domains.length;
                is_undoing = false;
                graph.layout.xaxis.domain = x_domains[0];
                graph.layout.yaxis.domain = [0, 1];
                render();
                const n_settled = x_domains.length;
                graph.layout.xaxis.domain = [0, 1];
                render();
                console.log(JSON.stringify([n_undone, n_settled, x_domains]));
                """
            n_undone, n_settled, x_domains = JSON.parse(read(`$(NodeJS_22_jll.node()) -e $(program)`, String))
            @test n_undone == 1
            @test n_settled == 1
            @test x_domains == [[0, 0.5], [0, 0.5]]
            return nothing
        end

        # A host which purges the graph and draws it anew attaches the script again, so the hooks listen to the new
        # graph, from a fresh start. Attaching the same graph again, or a purged one, adds nothing.
        nested_test("reattached") do
            graph.configuration.x_axis.scale.minimum = 0
            graph.configuration.x_axis.scale.maximum = 100
            graph.configuration.y_axis.scale.minimum = 0
            graph.configuration.y_axis.scale.maximum = 100
            figure_json = graph_to_json(graph; kind = ScriptedFigure)
            program = """
                $(SOME_GRAPHS_SCRIPT)
                const figure = $(figure_json);
                const listener_of = (handlers) => (event, handler) => (handlers[event] ??= []).push(handler);
                const count = (handlers) => Object.values(handlers).reduce((total, list) => total + list.length, 0);
                const first_handlers = {};
                const graph = {
                  data: figure.data,
                  layout: figure.layout,
                  on: listener_of(first_handlers),
                  _fullLayout: { _size: { w: 800, h: 400 } },
                };
                const plotly = { relayout: () => {}, update: () => {}, restyle: () => {} };
                some_graphs_attach(graph, plotly);
                const n_first = count(first_handlers);
                some_graphs_attach(graph, plotly);
                const n_again = count(first_handlers);
                graph._some_graphs_last_change_per_hook = { same_scale: "stale" };
                // Like Plotly's purge, then its drawing anew.
                delete graph.on;
                some_graphs_attach(graph, plotly);
                const second_handlers = {};
                graph.on = listener_of(second_handlers);
                some_graphs_attach(graph, plotly);
                const kept = (graph._some_graphs_last_change_per_hook || {}).same_scale ?? null;
                console.log(JSON.stringify([n_first, n_again, count(second_handlers), kept]));
                """
            n_first, n_again, n_second, kept = JSON.parse(read(`$(NodeJS_22_jll.node()) -e $(program)`, String))
            @test n_first > 0
            @test n_again == n_first
            @test n_second == n_first
            @test kept != "stale"
            return nothing
        end

        # A rounding error never puts a domain outside [0, 1] (a range of 0.7 does at some sizes, unless clamped).
        nested_test("rounding") do
            graph.configuration.x_axis.scale.minimum = 0
            graph.configuration.x_axis.scale.maximum = 0.7
            graph.configuration.y_axis.scale.minimum = 0
            graph.configuration.y_axis.scale.maximum = 0.7
            graph.configuration.figure.size.height = 450
            domains = Float32[]
            for width in 400:700
                graph.configuration.figure.size.width = width
                layout = graph.fig.layout
                append!(domains, layout[:xaxis][:domain], layout[:yaxis][:domain])
            end
            @test all(0 .<= domains .<= 1)
            return nothing
        end

        # Without a known size, the page has a script which does the same as the page's width changes.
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
            @test occursin("function some_graphs_attach(graph, plotly", SOME_GRAPHS_SCRIPT)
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

        nested_test("continuous") do
            graph.data.edges.colors.vector = collect(1:5)
            @test_throws "continuous colors for edges are not implemented" validate(ValidationContext(["graph"]), graph)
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

                # Every edge of a category (and its outline) is in the category's legend group, so a legend click hides
                # and shows all of them, not only the edge which shows in the legend.
                nested_test("groups") do
                    edges_traces = [trace for trace in graph.fig.data if get(trace, :mode, nothing) == "lines"]
                    @test length(edges_traces) == 10
                    groups = [get(trace, :legendgroup, nothing) for trace in edges_traces]
                    categories = ["Foo", "Bar", "Baz", "Bar", "Foo"]
                    @test groups == repeat(["Edges " * category for category in categories]; inner = 2)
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
                @test some_graphs_value(flip_graph_axes(graph).data.selection.box) == (5, 50, 25, 75)
                @test some_graphs_value(flip_graph_axes!(graph).data.selection.box) == (5, 50, 25, 75)
            end

            nested_test("polygon") do
                graph.data.selection.polygon = [(10, 0), (90, 40), (70, 90)]
                @test some_graphs_value(flip_graph_axes(graph).data.selection.polygon) == [(0, 10), (40, 90), (90, 70)]
                @test some_graphs_value(flip_graph_axes!(graph).data.selection.polygon) == [(0, 10), (40, 90), (90, 70)]
            end
        end

        nested_test("invalid") do
            context = ValidationContext(["graph"])

            nested_test("both") do
                graph.data.selection.box = (25, 75, 5, 50)
                graph.data.selection.polygon = [(10, 0), (90, 40), (70, 90)]
                @test_throws chomp("""
                                   ArgumentError: can't specify both graph.data.selection.box
                                   and graph.data.selection.polygon
                                   """) validate(context, graph)
            end

            nested_test("finite") do
                graph.data.selection.box = (NaN, 75, 5, 50)
                @test_throws "ArgumentError: non-finite graph.data.selection.box[1]: NaN" validate(context, graph)
            end

            nested_test("range") do
                graph.data.selection.box = (25, 75, 50, 5)
                @test_throws chomp("""
                                   ArgumentError: range low limit graph.data.selection.box[3]: 50.0
                                   is above high limit graph.data.selection.box[4]: 5.0
                                   """) validate(context, graph)
            end

            nested_test("vertices") do
                graph.data.selection.polygon = [(10, 0), (90, 40)]
                @test_throws chomp("""
                                   ArgumentError: too few vertices in graph.data.selection.polygon: 2
                                   is not at least: 3
                                   """) validate(context, graph)
            end

            nested_test("log") do
                graph.configuration.y_axis.scale.log_base = Log10Base
                graph.configuration.y_axis.scale.log_regularization = 1
                graph.data.selection.polygon = [(10, -1), (90, 40), (70, 90)]
                @test_throws (
                    "ArgumentError: too low " *
                    "(graph.data.selection.polygon[1].y + graph.configuration.y_axis.scale.log_regularization)"
                ) validate(context, graph)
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

                            nested_test("!show") do
                                graph.configuration.points.colors.legend =
                                    LegendConfiguration(; show = false, font = FontConfiguration(; is_bold = true))
                                legend = "graph.configuration.points.colors.legend"
                                message = "can't specify $(legend).font w/o $(legend).show"
                                @test_throws "ArgumentError: $(message)" validate(ValidationContext(["graph"]), graph)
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

            nested_test("!color") do
                graph.configuration.points.colors.palette = AutomaticColors(; empty_color = nothing)
                @test_throws chomp("""
                                   ArgumentError: empty graph.data.points.colors.vector[2]
                                   for graph.configuration.points.colors.palette.empty_color: nothing
                                   """) graph.fig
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

        nested_test("~numeric") do
            graph.data.points.colors.vector = collect(0:10)
            @test_throws chomp("""
                               ArgumentError: numeric graph.data.points.colors.vector
                               specified for automatic graph.configuration.points.colors.palette
                               """) graph.fig
        end

        nested_test("~missing") do
            graph.data.points.colors.vector = nothing
            @test_throws chomp("""
                               ArgumentError: must specify (categorical) graph.data.points.colors.vector
                               for automatic graph.configuration.points.colors.palette
                               """) graph.fig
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

                nested_test("()") do
                    test_html(graph, "points.sizes.legend.categorical.html")
                    return nothing
                end

                # The browser script keeps the pixel gap between the two legends of a column exact when the plot is
                # drawn at another height.
                nested_test("pixels") do
                    mismatches, n_patches =
                        pixels_mismatches(graph; from_size = PixelSize(700, 450), to_size = PixelSize(1300, 900))
                    @test mismatches == []
                    meta = JSON.parse(graph.scripted_json)["layout"]["meta"]["some_graphs_pixels"]
                    @test any(endswith(patch["path"], ".y") for patch in meta["patches"])
                    @test n_patches > 0
                    return nothing
                end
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
        x = VectorValuesData(; vector = collect(0:10) .* 10),
        y = VectorValuesData(; vector = collect(0:10) .^ 2),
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

    nested_test("invalid") do
        context = ValidationContext(["graph"])

        nested_test("!mask") do
            graph.data.points.mask = fill(false, 11)
            @test_throws "ArgumentError: all entries hidden by graph.data.points.mask" validate(context, graph)
        end

        # The points of a line are connected in the order given, so an order of them has no meaning.
        nested_test("order") do
            graph.data.points.order = reverse(collect(1:11))
            @test_throws "no effect for specified graph.data.points.order" validate(context, graph)
        end

        nested_test("points_size") do
            graph.configuration.points_size = 6

            @test_throws "can't specify graph.configuration.points_size w/o graph.configuration.show_points" validate(
                context,
                graph,
            )
        end

        nested_test("points_color") do
            graph.configuration.points_color = "red"

            @test_throws "can't specify graph.configuration.points_color w/o graph.configuration.show_points" validate(
                context,
                graph,
            )
        end

        nested_test("diagonal") do
            nested_test("log") do
                graph.configuration.x_axis.scale.log_base = Log10Base
                graph.configuration.x_axis.scale.log_regularization = 1

                nested_test("configuration") do
                    graph.configuration.diagonal_bands.middle.offset = 1
                    message =
                        "diagonal bands require " *
                        "graph.configuration.(x_axis.scale.log_base == y_axis.scale.log_base)"
                    @test_throws message validate(context, graph)
                end

                nested_test("data") do
                    graph.data.diagonal_bands.middle_offset = 1
                    message =
                        "diagonal bands require " *
                        "graph.configuration.(x_axis.scale.log_base == y_axis.scale.log_base)"
                    @test_throws message validate(context, graph)
                end
            end

            nested_test("percent") do
                graph.configuration.x_axis.scale.percent = true

                nested_test("configuration") do
                    graph.configuration.diagonal_bands.middle.offset = 1
                    message =
                        "diagonal bands require " * "graph.configuration.(x_axis.scale.percent == y_axis.scale.percent)"
                    @test_throws message validate(context, graph)
                end

                nested_test("data") do
                    graph.data.diagonal_bands.middle_offset = 1
                    message =
                        "diagonal bands require " * "graph.configuration.(x_axis.scale.percent == y_axis.scale.percent)"
                    @test_throws message validate(context, graph)
                end
            end
        end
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
                x = VectorValuesData(; vector = collect(0:10) .* 10),
                y = VectorValuesData(; vector = collect(0:10) .^ 2),
            ),
            LineData(; x = VectorValuesData(; vector = [0, 90]), y = VectorValuesData(; vector = [50, 0])),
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

    nested_test("invalid") do
        context = ValidationContext(["graph"])

        nested_test("!mask") do
            graph.data.lines[2].points.mask = [false, false]

            nested_test("shown") do
                @test_throws "ArgumentError: all entries hidden by graph.data.lines[2].points.mask" validate(
                    context,
                    graph,
                )
            end

            nested_test("hidden") do
                graph.data.lines[2].is_shown = false
                @test validate(context, graph) === nothing
            end
        end

        nested_test("!is_shown") do
            graph.data.lines[1].is_shown = false
            graph.data.lines[2].is_shown = false
            @test_throws "ArgumentError: no is_shown graph.data.lines" validate(context, graph)
        end

        nested_test("log") do
            graph.configuration.stacking = StackFractions
            graph.configuration.y_axis.scale.log_base = Log10Base
            message = "can't specify both graph.configuration.stacking and graph.configuration.y_axis.scale.log_base"
            @test_throws message validate(context, graph)
        end

        nested_test("negative") do
            graph.configuration.stacking = StackFractions
            graph.data.lines[1].y.vector[1] = -1
            @test_throws chomp("""
                               ArgumentError: too low scaled graph.data.lines[1].y.vector[1]: -1.0
                               is not at least: 0
                               when using graph.configuration.stacking: StackFractions
                               """) validate(context, graph)
        end

        nested_test("stacked_hovers") do
            graph.configuration.stacking = StackValues
            graph.data.lines[2].points.hover_lines = [["A", "B"]]
            @test_throws chomp("""
                               ArgumentError: can't specify both graph.data.lines[2].points.(names,hover_lines)
                               and graph.configuration.stacking
                               """) validate(context, graph)
        end

        nested_test("legend") do
            graph.configuration.legend.show = true
            @test_throws "must specify graph.data.lines[1].name for graph.configuration.legend.show" validate(
                context,
                graph,
            )
        end

        nested_test("legend_entry") do
            graph.configuration.legend.show = true
            graph.data.lines[1].name = "Foo"
            @test_throws "must specify graph.data.lines[2].name for graph.configuration.legend.show" validate(
                context,
                graph,
            )
        end

        nested_test("~titles") do
            graph.data.lines[1].x.title = "Foo"
            graph.data.lines[2].x.title = "Bar"
            @test_throws chomp("""
                               ArgumentError: conflicting graph.data.lines[2].x.title: Bar
                               is different from graph.data.lines[1].x.title: Foo
                               """) validate(context, graph)
        end

        nested_test("~colors") do
            graph.data.lines[2].color = "Oobleck"
            @test_throws "ArgumentError: invalid graph.data.lines[2].color: Oobleck" validate(context, graph)
        end

        nested_test("~points_colors") do
            graph.data.lines[2].points_color = "Oobleck"
            @test_throws "ArgumentError: invalid graph.data.lines[2].points_color: Oobleck" validate(context, graph)
        end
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

    nested_test("unify") do
        lines_points_xs = [[0.0, 1.0, 2.0], [0.25, 0.5, 1.5, 2.5]]
        lines_points_ys = [[-0.2, 1.2, 1.8], [0.1, 1.0, 0.5, 2.0]]
        unified_points_xs, unified_points_ys, stacked_range =
            SomeGraphs.Scatters.unify_lines_points(lines_points_xs, lines_points_ys)

        @test isapprox(stacked_range.minimum, -0.2)
        @test isapprox(stacked_range.maximum, 3.05)

        @test isapprox(
            unified_points_xs,
            [  #
                [0.0, 0.25, 0.5, 1.0, 1.5, 2.0, 2.0, 2.0, 2.5],  #
                [0.0, 0.0, 0.25, 0.25, 0.25, 0.5, 1.0, 1.5, 2.0, 2.5],  #
            ],
        )
        @test isapprox(
            unified_points_ys,
            [  #
                [-0.2, 0.15, 0.5, 1.2, 1.5, 1.8, 0.0, 0.0],  #
                [0.0, 0.0, 0.1, 1.0, 0.75, 0.5, 1.25, 2.0],  #
            ],
        )
    end
end
