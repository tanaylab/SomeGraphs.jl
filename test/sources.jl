nested_test("sources") do
    nested_test("hovers") do
        nested_test("vector") do
            entities = VectorEntitiesData()
            add_hovers!(entities, ["a", "b"])
            @test hover_lines_texts(some_graphs_value(entities.hover_lines)) == ["a", "b"]
            add_hovers!(entities, ["1", "2"]; title = "N")
            @test hover_lines_texts(some_graphs_value(entities.hover_lines)) == ["a<br>N: 1", "b<br>N: 2"]
            # A line which an entity's hover already has isn't added again.
            add_hovers!(entities, ["1", "3"]; title = "N")
            @test hover_lines_texts(some_graphs_value(entities.hover_lines)) == ["a<br>N: 1", "b<br>N: 2<br>N: 3"]
            @test_throws chomp("""
                               ArgumentError: invalid size of added hovers: (3,)
                               is different from size of existing hovers: (2,)
                               """) add_hovers!(entities, ["x", "y", "z"])
        end

        nested_test("matrix") do
            entities = MatrixEntitiesData()
            add_hovers!(entities, ["a" "b"; "c" "d"]; title = "L")
            @test hover_lines_texts(some_graphs_value(entities.hover_lines)) == ["L: a" "L: b"; "L: c" "L: d"]
            add_hovers!(entities, ["1" "2"; "3" "4"])
            @test hover_lines_texts(some_graphs_value(entities.hover_lines)) ==
                  ["L: a<br>1" "L: b<br>2"; "L: c<br>3" "L: d<br>4"]
        end
    end

    nested_test("sinks") do
        graph = heatmap_graph()
        graph.data.entries.matrix = [1.0 2.0; 3.0 4.0]
        annotation = columns_annotations_colors_vector_fields(graph; index = add_columns_annotation!(graph))
        groups = columns_groups_vector_data_fields(graph)

        # The name of a type, for comparing what was visited.
        function visited_names(visit::Function, sinks::Union{Sinks, Graph})::Vector{Symbol}
            names = Symbol[]
            visit(sinks) do sink
                push!(names, typeof(sink).name.name)
                return nothing
            end
            return names
        end

        nested_test("data") do
            nested_test("()") do
                @test visited_names(visit_data_sinks, annotation) == [:VectorTitledData, :VectorEntitiesData]
                return nothing
            end

            nested_test("shared") do
                # Both views are of the columns, so they share one entities, which is visited once.
                @test visited_names(visit_data_sinks, (annotation, groups)) ==
                      [:VectorTitledData, :VectorEntitiesData, :VectorOnlyData]
                return nothing
            end

            nested_test("repeated") do
                @test visited_names(visit_data_sinks, [annotation, annotation]) ==
                      [:VectorTitledData, :VectorEntitiesData]
                return nothing
            end

            nested_test("configuration") do
                # A configuration struct holds no data, so it is not visited at all.
                @test visited_names(visit_data_sinks, graph.configuration.entries.colors) == Symbol[]
                return nothing
            end

            nested_test("matrix") do
                # The rows and columns entities belong to their sides, so the entries are all that is visited.
                @test visited_names(visit_data_sinks, entries_matrix_fields(graph)) ==
                      [:MatrixTitledData, :MatrixEntitiesData]
                return nothing
            end

            nested_test("side") do
                @test visited_names(visit_data_sinks, columns_side(graph)) == [:VectorEntitiesData, :ArrangementData]
                return nothing
            end

            nested_test("side+groups") do
                # The groups view shares the entities of the side, which is visited once.
                @test visited_names(visit_data_sinks, (columns_side(graph), groups)) ==
                      [:VectorEntitiesData, :ArrangementData, :VectorOnlyData]
                return nothing
            end
        end

        nested_test("configuration") do
            nested_test("()") do
                @test visited_names(visit_configuration_sinks, annotation) == [:ColorsConfiguration]
                return nothing
            end

            nested_test("mixed") do
                # The groups have no configuration, so only the annotation's is visited.
                @test visited_names(visit_configuration_sinks, [annotation, groups]) == [:ColorsConfiguration]
                return nothing
            end

            nested_test("data") do
                @test visited_names(visit_configuration_sinks, graph.data.columns.entities) == Symbol[]
                return nothing
            end

            # A role which isn't colors reaches a different configuration, through a different view.
            nested_test("axis") do
                points = points_graph()
                @test visited_names(visit_configuration_sinks, x_axis_vector_fields(points)) == [:AxisConfiguration]
                return nothing
            end

            nested_test("sizes") do
                points = points_graph()
                @test visited_names(visit_configuration_sinks, points_sizes_vector_fields(points)) ==
                      [:SizesConfiguration]
                return nothing
            end
        end

        nested_test("graph") do
            nested_test("leaves") do
                # The colors of the annotation are held in the data of the graph, and are reached too.
                names = visited_names(visit_graph_parts, graph)
                @test count(==(:ColorsConfiguration), names) == 2
                @test count(==(:ArrangementData), names) == 2
                @test :MatrixTitledData in names
                return nothing
            end

            nested_test("containers") do
                names = visited_names(visit_graph_parts, graph)
                @test :Graph in names
                @test :HeatmapGraphConfiguration in names
                @test count(==(:HeatmapSideData), names) == 2
                return nothing
            end

            # The sizes of the graph's figure aren't a part of the graph.
            nested_test("sizes") do
                sized = heatmap_graph(; entries = MatrixTitledData(; matrix = [1.0 2.0; 3.0 4.0]))
                @test final_sizes(sized).figure.width > 0
                @test !(:GraphSizes in visited_names(visit_graph_parts, sized))
                return nothing
            end

            nested_test("scales") do
                # A leaf is not walked into, so the scales held by the axes and the colors are not visited on their own.
                @test !(:ScaleConfiguration in visited_names(visit_graph_parts, graph))
                return nothing
            end

            nested_test("legends") do
                # Every struct which has a legend is reached, whether it is a leaf or not.
                points = points_graph()
                lines = lines_graph()
                for every_graph in (points, lines)
                    visit_graph_parts(every_graph) do part
                        if hasproperty(part, :legend)
                            part.legend.show = true
                        end
                        return nothing
                    end
                end
                @test points.configuration.points.colors.legend.show
                @test points.configuration.edges.sizes.legend.show
                @test lines.configuration.legend.show
                return nothing
            end

            nested_test("every") do
                # Every graph kind, with one of each part it holds in a vector, is walked without a missing method.
                for every_graph in (
                    points_graph(),
                    line_graph(),
                    lines_graph(; lines = [LineData()]),
                    distribution_graph(),
                    distributions_graph(; distributions = [DistributionData()]),
                    bars_graph(; annotations = [AnnotationData()]),
                    series_bars_graph(; series = [SeriesData()], annotations = [AnnotationData()]),
                    heatmap_graph(),
                )
                    @test !isempty(visited_names(visit_graph_parts, every_graph))
                end
                return nothing
            end

            nested_test("scale") do
                # A scale is not walked into from the leaf which holds it, but it may be given on its own.
                @test visited_names(visit_configuration_sinks, graph.configuration.entries.colors.scale) ==
                      [:ScaleConfiguration]
                return nothing
            end

            nested_test("placement") do
                # The computed placement of a heatmap is cached for the graph. It isn't a part of the graph.
                placed = heatmap_graph()
                placed.data.entries.matrix = [1.0 2.0; 3.0 4.0]
                placement = graph_placement(placed)
                @test graph_placement(placed) === placement
                @test !(:HeatmapGraphPlacement in visited_names(visit_graph_parts, placed))
                return nothing
            end

            nested_test("unknown") do
                # A struct of this package without a method of its own is an error, rather than silently skipped.
                @test_throws MethodError SomeGraphs.Common.visit_graph_parts(
                    identity,
                    AutomaticColors(),
                    Base.IdSet{Any}(),
                )
                return nothing
            end
        end

        nested_test("invalid") do
            @test_throws "not a graph data or configuration struct: String" visit_data_sinks(identity, ["not a sink"])
        end

        nested_test("compound") do
            # A source written the intended way: a compound method which walks, a method per struct it writes, and an
            # explicit no-op for the structs it ignores. A struct it says nothing about is an error, not a loop.
            function source!(
                sinks::Union{AnyContainer, ConfigurationLeaf, Tuple, AbstractVector},
                values::AbstractVector{<:Real},
            )::Nothing
                visit_data_sinks(sinks) do sink
                    return source!(sink, values)
                end
                return nothing
            end

            function source!(values_data::VectorTitledData, values::AbstractVector{<:Real})::Nothing
                values_data.vector = values
                return nothing
            end

            function source!(::VectorEntitiesData, ::AbstractVector{<:Real})::Nothing
                return nothing
            end

            points = points_graph()
            source!(x_axis_vector_fields(points), [1.0, 2.0])
            @test points.data.x.vector == [1.0, 2.0]

            source!((points.data.y, points.data.points.entities), [3.0, 4.0])
            @test points.data.y.vector == [3.0, 4.0]

            # A configuration leaf contains no data, so it is walked and nothing is found.
            source!(points.configuration.x_axis, [5.0, 6.0])
            @test points.data.x.vector == [1.0, 2.0]

            @test_throws MethodError source!(graph.data.entries, [5.0, 6.0])
            @test_throws MethodError source!(entries_matrix_fields(graph), [5.0, 6.0])
        end
    end

    nested_test("puts") do
        points = points_graph()
        heatmap = heatmap_graph()
        heatmap.data.entries.matrix = [1.0 2.0; 3.0 4.0]

        # A value per entry goes to the values of a role and to a hover line, and only the values half is a vector.
        nested_test("halves") do
            put_vector_data!(points.data.x, Float32[1.0, 2.0, 3.0, 4.0]; title = "ignored")
            @test points.data.x.vector == Float32[1.0, 2.0, 3.0, 4.0]
            @test isempty(points.data.points.entities.hover_lines)

            put_vector_data!(points_entities(points), Float32[1.0, 2.0, 3.0, 4.0]; title = "X")
            @test hover_lines_texts(some_graphs_value(points.data.points.entities.hover_lines))[1] == "X: 1.00"
            return nothing
        end

        # Without a hover format, floating point values show 3 significant digits, and other values are shown as is.
        nested_test("default") do
            put_vector_data!(points_entities(points), [0.1 + 0.2, 1.0e-5, NaN, 12345.678]; title = "F")
            @test hover_lines_texts(some_graphs_value(points.data.points.entities.hover_lines)) ==
                  ["F: 0.300", "F: 0.000\u202f010\u202f0", "F: NaN", "F: 12\u202f300"]
            put_vector_data!(points_entities(points), [1, 2, 3, 4]; title = "I")
            @test hover_lines_texts(some_graphs_value(points.data.points.entities.hover_lines))[1] == "F: 0.300<br>I: 1"
            return nothing
        end

        nested_test("strings") do
            put_vector_data!(x_axis_vector_fields(points), ["a", "b"]; title = "S")
            @test points.data.x.vector == ["a", "b"]
            @test hover_lines_texts(some_graphs_value(points.data.points.entities.hover_lines)) == ["S: a", "S: b"]
            return nothing
        end

        # Values which aren't hovered go to the values of the role only.
        nested_test("!hovered") do
            put_vector_data!(x_axis_vector_fields(points), ["a", "b"]; title = "S", is_hovered = false)
            @test points.data.x.vector == ["a", "b"]
            @test isempty(points.data.points.entities.hover_lines)
            return nothing
        end

        # A hover format changes only the hover line, not the values.
        nested_test("formats") do
            values = [0.012345, 250000]
            for (hover_format, hovers) in (
                (number_format(; digits = 2), ["F: 0.01", "F: 250\u202f000.00"]),
                (number_format(; digits = 2, separated = false), ["F: 0.01", "F: 250000.00"]),
                (number_format(; sigdigits = 3), ["F: 0.012\u202f3", "F: 250\u202f000"]),
                (number_format(; sigdigits = 3, separated = false), ["F: 0.0123", "F: 250000"]),
                (scientific_format(; digits = 2), ["F: 1.23e-02", "F: 2.50e+05"]),
                (percent_format(; digits = 1), ["F: 1.2%", "F: 25\u202f000\u202f000.0%"]),
                (percent_format(; sigdigits = 3), ["F: 1.23%", "F: 25\u202f000\u202f000%"]),
            )
                graph = points_graph()
                put_vector_data!(x_axis_vector_fields(graph), values; title = "F", hover_format)
                @test graph.data.x.vector == values
                @test hover_lines_texts(some_graphs_value(graph.data.points.entities.hover_lines)) == hovers
            end

            # The digits are grouped by 3 on both sides of the decimal point, but never in the exponent.
            @test some_graphs_value(number_format(; digits = 6))(-1234.000123) == "-1\u202f234.000\u202f123"
            @test some_graphs_value(scientific_format(; digits = 4))(12345678) == "1.234\u202f6e+07"
            @test some_graphs_value(number_format(; digits = 0))(123) == "123"
            @test some_graphs_value(number_format(; digits = 2))(NaN) == "NaN"

            # Significant digits keep their trailing zeros, carry into the next magnitude, and never go scientific.
            @test some_graphs_value(number_format(; sigdigits = 3))(25) == "25.0"
            @test some_graphs_value(number_format(; sigdigits = 3))(9.996) == "10.0"
            @test some_graphs_value(number_format(; sigdigits = 3))(0) == "0.00"
            @test some_graphs_value(number_format(; sigdigits = 3))(-0.00123) == "-0.001\u202f23"
            @test some_graphs_value(number_format(; sigdigits = 3))(NaN) == "NaN"
            @test some_graphs_value(percent_format(; sigdigits = 3))(0.00123) == "0.123%"

            # A log hover adds the exponent of the shown value, if it is positive; with no log base it is the format.
            @test some_graphs_value(log_hover_format(number_format(; sigdigits = 3); log_base = Log2Base))(0.25) ==
                  "0.250 (<sub>2</sub>-2.00)"
            @test some_graphs_value(
                log_hover_format(percent_format(; sigdigits = 3); log_base = Log10Base, percent = true),
            )(
                0.001,
            ) == "0.100% (<sub>10</sub>-1.00)"
            @test some_graphs_value(log_hover_format(number_format(; digits = 0); log_base = Log10Base))(0) == "0"
            @test some_graphs_value(log_hover_format(number_format(; digits = 0); log_base = nothing))(100) == "100"

            # Without a given format, a float has 3 significant digits, and anything else is as Julia prints it.
            @test DEFAULT_HOVER_FORMAT isa NumberFormat
            @test DEFAULT_HOVER_FORMAT.sigdigits == 3
            @test SomeGraphs.Common.DEFAULT_SOME_GRAPHS_HOVER_FORMAT(0.25) == "0.250"
            @test SomeGraphs.Common.DEFAULT_SOME_GRAPHS_HOVER_FORMAT(7) == "7"
            @test SomeGraphs.Common.DEFAULT_SOME_GRAPHS_HOVER_FORMAT.plotly == "%{value:.3g}"

            # The Plotly template formats the value as Plotly holds it: the percent, or the exponent on a log scale.
            @test some_graphs_value(number_format(; digits = 2)).plotly == "%{value:.2f}"
            @test some_graphs_value(number_format(; sigdigits = 3)).plotly == "%{value:.3g}"
            @test some_graphs_value(scientific_format(; digits = 2)).plotly == "%{value:.2e}"
            @test some_graphs_value(percent_format(; digits = 1)).plotly == "%{value:.1f}%"
            @test some_graphs_value(percent_format(; sigdigits = 3)).plotly == "%{value:.3g}%"
            @test some_graphs_value(log_hover_format(number_format(; sigdigits = 3); log_base = Log2Base)).plotly ==
                  "<sub>2</sub>%{value:.2f}"
            @test some_graphs_value(
                log_hover_format(percent_format(; digits = 1); log_base = Log10Base, percent = true),
            ).plotly == "<sub>10</sub>%{value:.2f}"
            @test some_graphs_value(log_hover_format(number_format(; digits = 0); log_base = nothing)).plotly ==
                  "%{value:.0f}"

            # Exactly one of the digits and the significant digits.
            @test_throws "exactly one of digits and sigdigits must be given" number_format()
            @test_throws "exactly one of digits and sigdigits must be given" number_format(; digits = 2, sigdigits = 3)
            @test_throws "exactly one of digits and sigdigits must be given" percent_format(; digits = 2, sigdigits = 3)

            put_matrix_data!(
                entries_matrix_fields(heatmap),
                [0.25 1.0; 0.5 0.0];
                hover_format = percent_format(; digits = 1),
            )
            @test hover_lines_texts(some_graphs_value(heatmap.data.cells.hover_lines)) ==
                  ["25.0%" "100.0%"; "50.0%" "0.0%"]
            return nothing
        end

        # The browser half of each format gives the same text as its Julia half.
        nested_test("javascript") do
            values = Float64[
                0.0,
                -0.0,
                NaN,
                Inf,
                -Inf,
                0.125,
                -0.125,
                0.001,
                0.25,
                1.0,
                4.0,
                9.995,
                1234.5,
                1e-7,
                250000.0,
                1e21,
            ]
            formats = some_graphs_value.([
                DEFAULT_HOVER_FORMAT,
                number_format(; digits = 2),
                number_format(; sigdigits = 3, separated = false),
                scientific_format(; digits = 2),
                percent_format(; digits = 1),
                percent_format(; sigdigits = 3),
                log_hover_format(number_format(; sigdigits = 3); log_base = Log2Base),
                log_hover_format(number_format(; digits = 0); log_base = Log10Base),
                log_hover_format(percent_format(; sigdigits = 3); log_base = Log10Base, percent = true),
                log_hover_format(percent_format(; digits = 2); log_base = Log2Base, percent = true),
            ])
            literals = [
                isnan(value) ? "NaN" : isinf(value) ? (value > 0 ? "Infinity" : "-Infinity") : repr(value) for
                value in values
            ]
            program = """
                const values = [$(join(literals, ", "))];
                const formats = [$(join((format.javascript for format in formats), ",\n"))];
                for (const value of values) {
                  for (const format of formats) {
                    console.log(format(value));
                  }
                }
                """
            javascript_texts = split(chomp(read(`$(NodeJS_22_jll.node()) -e $(program)`, String)), "\n")
            julia_texts = [format(value) for value in values for format in formats]
            @test javascript_texts == julia_texts
            return nothing
        end

        # The hovers of sparse values are a dense vector of strings, since `SparseArrays` doesn't support strings.
        nested_test("sparse") do
            values = sparsevec([2], [3.0], 2)
            for (hover_format, hovers) in
                ((nothing, ["S: 0.00", "S: 3.00"]), (number_format(; digits = 1), ["S: 0.0", "S: 3.0"]))
                graph = points_graph()
                put_vector_data!(x_axis_vector_fields(graph), values; title = "S", hover_format)
                @test hover_lines_texts(some_graphs_value(graph.data.points.entities.hover_lines)) == hovers
                @test hover_lines_texts(some_graphs_value(graph.data.points.entities.hover_lines)) isa
                      Vector{<:AbstractString}
            end
            return nothing
        end

        nested_test("names") do
            put_vector_names_data!(x_axis_vector_fields(points), ["a", "b"])
            @test points.data.points.entities.names == ["a", "b"]
            @test points.data.x.vector === nothing
            @test entities_hovers(some_graphs_value(points.data.points.entities)) == ["a", "b"]
            @test entities_hovers(some_graphs_value(points.data.points.entities); names_title = "N") == ["N: a", "N: b"]
            return nothing
        end

        nested_test("!names") do
            put_vector_names_data!(x_axis_vector_fields(points), ["a", "b"])
            @test_throws "the entities already have other names" put_vector_names_data!(
                x_axis_vector_fields(points),
                ["a", "b", "c"],
            )
            @test points.data.points.entities.names == ["a", "b"]
            return nothing
        end

        nested_test("mask") do
            put_vector_mask_data!(x_axis_vector_fields(points), [true, false, true, false])
            @test points.data.points.entities.mask == [true, false, true, false]
            return nothing
        end

        nested_test("order") do
            put_vector_order_data!(x_axis_vector_fields(points), [2, 1, 4, 3])
            @test points.data.points.entities.order == [2, 1, 4, 3]
            return nothing
        end

        nested_test("matrix") do
            put_matrix_data!(entries_matrix_fields(heatmap), [5.0 6.0; 7.0 8.0]; title = "M")
            @test heatmap.data.entries.matrix == [5.0 6.0; 7.0 8.0]
            @test hover_lines_texts(some_graphs_value(heatmap.data.cells.hover_lines)) ==
                  ["M: 5.00" "M: 6.00"; "M: 7.00" "M: 8.00"]
            return nothing
        end

        # A side of a heatmap reaches its entities and its arrangement; the puts write the entities and pass over the
        # arrangement.
        nested_test("side") do
            side = rows_side(heatmap)
            put_vector_names_data!(side, ["A", "B"])
            put_vector_mask_data!(side, [true, false])
            put_vector_order_data!(side, [2, 1])
            put_vector_data!(side, Float32[1.0, 2.0]; title = "X")
            @test heatmap.data.rows.entities.names == ["A", "B"]
            @test heatmap.data.rows.entities.mask == [true, false]
            @test heatmap.data.rows.entities.order == [2, 1]
            @test hover_lines_texts(some_graphs_value(heatmap.data.rows.entities.hover_lines)) == ["X: 1.00", "X: 2.00"]
            @test heatmap.data.rows.arrangement.groups.vector === nothing
            @test_throws "can't name the rows and columns of a vector sink" put_matrix_names_data!(
                side;
                name_per_row = ["A"],
                name_per_column = ["B"],
            )
            return nothing
        end

        # An annotation's values put through its view add their line to the hovers of its side, which all the hovers
        # of the side (the annotation's included) show.
        nested_test("annotation") do
            annotation = rows_annotations_colors_vector_fields(heatmap; index = add_rows_annotation!(heatmap))
            put_vector_data!(annotation, ["P", "Q"]; title = "kind")
            @test heatmap.data.rows.annotations[1].values.vector == ["P", "Q"]
            @test hover_lines_texts(some_graphs_value(heatmap.data.rows.entities.hover_lines)) == ["kind: P", "kind: Q"]
            return nothing
        end

        # Joined hovers skip missing parts, and lines an earlier part already has.
        nested_test("joined") do
            @test joined_hovers(nothing, nothing) === nothing
            @test joined_hovers(["a", "b"], nothing) == ["a", "b"]
            @test joined_hovers(["a", "b"], ["a<br>x", ""], ["y", "b"]) == ["a<br>x<br>y", "b"]
            @test joined_hovers(["", "b"], ["x", ""]) == ["x", "b"]
            return nothing
        end

        # A configuration leaf is walked and nothing is found.
        nested_test("configuration") do
            put_vector_data!(points.configuration.x_axis, [1.0, 2.0])
            put_matrix_names_data!(
                heatmap.configuration.entries.colors;
                name_per_row = ["a", "b"],
                name_per_column = ["c", "d"],
            )
            @test points.data.x.vector === nothing
            @test heatmap.data.rows.entities.names === nothing
            return nothing
        end

        # A leaf of the other shape is an error.
        nested_test("mismatched") do
            matrix = entries_matrix_fields(heatmap)
            message = "can't put a value per entity into a matrix sink: MatrixTitledData"
            @test_throws message put_vector_data!(matrix, [1.0, 2.0])
            @test_throws message put_vector_names_data!(matrix, ["a", "b"])
            @test_throws message put_vector_mask_data!(matrix, [true, false])
            @test_throws message put_vector_order_data!(matrix, [2, 1])
            @test_throws message put_vector_tree_data!(matrix, nothing)
            @test_throws message put_entities_data!(matrix, VectorEntitiesData())
            @test_throws message put_arrangement_data!(matrix, ArrangementData())
            @test_throws "can't put a value per matrix entry into a vector sink: VectorTitledData" put_matrix_data!(
                x_axis_vector_fields(points),
                [1.0 2.0; 3.0 4.0],
            )
            @test_throws "can't name the rows and columns of a vector sink" put_matrix_names_data!(
                x_axis_vector_fields(points);
                name_per_row = ["a", "b"],
                name_per_column = ["c", "d"],
            )
            return nothing
        end

        # Booleans are put as strings, whether through a view or into a single leaf.
        nested_test("booleans") do
            message = "can't put Booleans as vector data (put them as strings)"
            @test_throws message put_vector_data!(x_axis_vector_fields(points), [true, false, true])
            @test_throws message put_vector_data!(points.data.x, BitVector([true, false, true]))
            @test_throws message put_vector_data!(points.data.points.entities, [true, false, true])
            @test points.data.x.vector === nothing
            return nothing
        end

        nested_test("matrix_names") do
            put_matrix_names_data!(
                entries_matrix_fields(heatmap).data;
                name_per_row = ["r1", "r2"],
                name_per_column = ["c1", "c2"],
            )
            @test heatmap.data.rows.entities.names == ["r1", "r2"]
            @test heatmap.data.columns.entities.names == ["c1", "c2"]

            other = heatmap_graph()
            put_matrix_names_data!(
                (entries_matrix_fields(other), heatmap.configuration.entries.colors);
                name_per_row = ["r3", "r4"],
                name_per_column = ["c3", "c4"],
            )
            @test other.data.rows.entities.names == ["r3", "r4"]
            @test other.data.columns.entities.names == ["c3", "c4"]
            return nothing
        end
    end

    nested_test("gets") do
        points = points_graph()
        heatmap = heatmap_graph()

        # All the roles of an axis share its entities, so the names put through one role are read through another.
        nested_test("names") do
            @test get_vector_names_data(points_colors_vector_fields(points)) === nothing
            put_vector_names_data!(x_axis_vector_fields(points), ["a", "b"])
            @test get_vector_names_data(points_colors_vector_fields(points)) == ["a", "b"]
            @test get_vector_names_data(points.data.x) === nothing
            return nothing
        end

        nested_test("side") do
            put_vector_names_data!(rows_side(heatmap), ["A", "B"])
            @test get_vector_names_data(rows_side(heatmap)) == ["A", "B"]
            @test get_vector_names_data(
                rows_annotations_colors_vector_fields(heatmap; index = add_rows_annotation!(heatmap)),
            ) == ["A", "B"]
            return nothing
        end

        # Entities with no names don't count, but named entities must agree.
        nested_test("several") do
            other = points_graph()
            put_vector_names_data!(x_axis_vector_fields(points), ["a", "b"])
            @test get_vector_names_data((x_axis_vector_fields(points), x_axis_vector_fields(other))) == ["a", "b"]
            put_vector_names_data!(x_axis_vector_fields(other), ["a", "c"])
            @test_throws "the sinks have entities with different names" get_vector_names_data((
                x_axis_vector_fields(points),
                x_axis_vector_fields(other),
            ))
            return nothing
        end

        nested_test("matrix_names") do
            no_names = (; name_per_row = nothing, name_per_column = nothing)
            matrix_names = (; name_per_row = ["r1", "r2"], name_per_column = ["c1", "c2"])
            @test get_matrix_names_data(entries_matrix_fields(heatmap)) == no_names
            put_matrix_names_data!(entries_matrix_fields(heatmap); matrix_names...)
            @test get_matrix_names_data(entries_matrix_fields(heatmap)) == matrix_names
            @test get_matrix_names_data(heatmap.configuration.entries.colors) == no_names
            @test get_vector_names_data(entries_matrix_fields(heatmap)) === nothing

            other = heatmap_graph()
            @test get_matrix_names_data((entries_matrix_fields(heatmap), entries_matrix_fields(other))) == matrix_names
            put_matrix_names_data!(
                entries_matrix_fields(other);
                name_per_row = ["r1", "r2"],
                name_per_column = ["c1", "c3"],
            )
            @test_throws "the sinks have entities with different names" get_matrix_names_data((
                entries_matrix_fields(heatmap),
                entries_matrix_fields(other),
            ))
            @test_throws "can't get the names of the rows and columns of a vector sink" get_matrix_names_data(
                x_axis_vector_fields(points),
            )
            return nothing
        end
    end
end
