# The hover text of each cell of the heatmap of a full figure of the `graph`, as Plotly reads it.
function full_hovers_texts(graph::HeatmapGraph)::Any
    trace = only(trace for trace in graph_to_figure(graph).data if haskey(trace.fields, :z))
    return JSON.parse(JSON.json(trace.fields[:text]))
end

# The hover text of each cell of the heatmap of a scripted figure of the `graph`, as `SOME_GRAPHS_SCRIPT` builds it.
function scripted_hovers_texts(graph::HeatmapGraph)::Any
    program = """
        $(SOME_GRAPHS_SCRIPT)
        const figure = $(graph_to_json(graph; kind = ScriptedFigure));
        const graph = { data: figure.data, layout: figure.layout, on: () => {} };
        let texts = null;
        const plotly = { restyle: (_graph, update) => { texts = update.text[0]; }, relayout: () => {} };
        some_graphs_attach(graph, plotly);
        console.log(JSON.stringify(texts));
        """
    return JSON.parse(read(`$(NodeJS_22_jll.node()) -e $(program)`, String))
end

# Whether the placement of the rows and of the columns of the `previous_graph` can be reused for the `graph`. A side
# said to be reusable must indeed be placed as before.
function reusable_sides(previous_graph::HeatmapGraph, graph::HeatmapGraph)::Tuple{Bool, Bool}
    reusable = SomeGraphs.Heatmaps.reusable_placement_sides(some_graphs_graph(previous_graph), some_graphs_graph(graph))
    if reusable.is_rows_reusable
        @test is_same_side_placement(graph_placement(previous_graph).rows, graph_placement(graph).rows)
    end
    if reusable.is_columns_reusable
        @test is_same_side_placement(graph_placement(previous_graph).columns, graph_placement(graph).columns)
    end
    return (reusable.is_rows_reusable, reusable.is_columns_reusable)
end

# Reuse the placement of the `previous_graph` for the `graph`, which must be placed exactly as if it were computed
# without reusing anything.
function test_reused_placement(previous_graph::HeatmapGraph, graph::HeatmapGraph)::HeatmapGraphPlacement
    graph_placement(previous_graph)
    computed_placement =
        SchemaConverter.schema_value(SomeGraphs.Heatmaps.compute_heatmap_placement(some_graphs_graph(graph)))
    reuse_placement!(graph, previous_graph)
    @test is_same_side_placement(computed_placement.rows, graph_placement(graph).rows)
    @test is_same_side_placement(computed_placement.columns, graph_placement(graph).columns)
    return graph_placement(graph)
end

# The placement cached for the `graph`, if it has one.
function cached_placement(graph::HeatmapGraph)::Maybe{HeatmapGraphPlacement}
    return get(SchemaConverter.PLACEMENT_PER_CONFIGURATION, graph.configuration, nothing)
end

# Whether two placements of a side put the entries in the same order, by the same tree if any.
function is_same_side_placement(previous_placement::SidePlacement, placement::SidePlacement)::Bool
    previous_hclust = previous_placement.hclust
    hclust = placement.hclust
    if previous_hclust === nothing || hclust === nothing
        return previous_placement.order == placement.order && previous_hclust === hclust
    else
        return previous_placement.order == placement.order &&
               previous_hclust.order == hclust.order &&
               previous_hclust.merges == hclust.merges
    end
end

nested_test("heatmaps") do
    graph = heatmap_graph(; entries = MatrixValuesData(; matrix = [
        0 1 2 3;
        7 6 5 4;
        8 9 10 11;
    ]))

    # The smallest figure leaves the least net data area beside what the graph spends on the dendogram and the gaps, and
    # a configured size below it is an error.
    nested_test("sizes") do
        nested_test("()") do
            sizes = graph.sizes
            @test (sizes.figure.width, sizes.figure.height) == (700, 450)
            @test sizes.plot.left > 0 && sizes.plot.left + sizes.plot.width < 700
            @test sizes.plot.top > 0 && sizes.plot.top + sizes.plot.height < 450
            @test some_graphs_value(sizes.data) == some_graphs_value(sizes.plot)
            @test sizes.minimal.width == sizes.figure.width - sizes.plot.width + 100
            return nothing
        end

        # The dendograms are beside the data area: the rows' right of it, and the columns' above it. The gaps are
        # within it.
        nested_test("overheads") do
            graph.configuration.rows.dendogram_size = 40
            graph.configuration.columns.dendogram_size = 30
            graph.data.columns.arrangement.groups.vector = [1, 1, 2, 2]
            sizes = graph.sizes
            @test (sizes.data.left, sizes.data.width) == (sizes.plot.left, sizes.plot.width - 40)
            @test (sizes.data.top, sizes.data.height) == (sizes.plot.top + 30, sizes.plot.height - 30)
            graph.configuration.columns.dendogram_size = 0
            sizes = graph.sizes
            @test sizes.minimal.width == sizes.figure.width - sizes.plot.width + 40 + 5 + 100
            graph.configuration.figure.size.width = sizes.minimal.width - 1
            @test_throws chomp("""
                               dendogram: 40
                               gaps between the columns groups: 5
                               leave a net data width of: 99
                               which is less than: 100
                               """) graph.fig
            return nothing
        end

        # The size of the data area may be given instead of the figure's, which then holds it beside the dendogram. The
        # data area includes the gaps, so a data size too small for them and the least net data area is an error.
        nested_test("data_size") do
            graph.configuration.rows.dendogram_size = 40
            graph.data.columns.arrangement.groups.vector = [1, 1, 2, 2]
            graph.configuration.figure.data_size.width = 300
            sizes = graph.sizes
            @test sizes.data.width == 300
            @test sizes.net_data.width == 295
            @test sizes.plot.width == 40 + 300
            @test graph.fig.layout[:width] == sizes.figure.width
            @test graph.configuration.figure.size.width === nothing
            graph.configuration.figure.data_size.width = 104
            @test_throws chomp("""
                               too low graph.configuration.figure.data_size.width: 104
                               gaps between the columns groups: 5
                               leave a net data width of: 99
                               which is less than: 100
                               """) graph.fig
            return nothing
        end

        # The least net data area may be configured, for each dimension.
        nested_test("minimal") do
            graph.configuration.figure.minimal_net_data_size.width = 50
            sizes = graph.sizes
            @test sizes.minimal.width == sizes.figure.width - sizes.plot.width + 50
            return nothing
        end

        # Without a configured size, the figure grows from Plotly's default size to fit.
        nested_test("grown") do
            graph.configuration.rows.dendogram_size = 800
            @test graph.sizes.plot.width == 800 + 100
            return nothing
        end

        # A side may have at most 10 shown entries per pixel by default.
        nested_test("entries") do
            graph = heatmap_graph(; entries = MatrixValuesData(; matrix = rand(Float32, 3, 1500)))
            sizes = graph.sizes
            @test sizes.minimal.width == sizes.figure.width - sizes.plot.width + 150
            graph.configuration.columns.max_entries_per_pixel = 5
            graph.fig
            sizes = graph.sizes
            @test sizes.minimal.width == sizes.figure.width - sizes.plot.width + 300
            return nothing
        end

        # The data size of given cells holds the shown entries and the gaps between their groups, rounded up. The cells
        # of a given data size are what the gaps leave of it, so converting back gives the same data size.
        nested_test("cells") do
            graph.data.columns.arrangement.groups.vector = [1, 1, 2, 2]

            nested_test("()") do
                data_size = heatmap_data_size(graph; cell_size = MaybeFloatSize(; width = 2.5, height = 3.3))
                @test (data_size.width, data_size.height) == (4 * 2.5 + 5, 10)
                cell_size = heatmap_cell_size(graph; data_size = PixelSize(15, 10))
                @test (cell_size.width, cell_size.height) == (2.5f0, 10.0f0 / 3)
                data_size = heatmap_data_size(graph; cell_size)
                @test (data_size.width, data_size.height) == (15, 10)
                return nothing
            end

            nested_test("nothing") do
                data_size = heatmap_data_size(graph; cell_size = MaybeFloatSize(; width = 2.5, height = nothing))
                @test (data_size.width, data_size.height) == (15, nothing)
                return nothing
            end

            nested_test("hidden") do
                graph.data.rows.entities.mask = [true, false, true]
                data_size = heatmap_data_size(graph; cell_size = FloatSize(; width = 1.0, height = 1.0))
                @test (data_size.width, data_size.height) == (4 + 5, 2)
                cell_size = heatmap_cell_size(graph; data_size = PixelSize(9, 2))
                @test (cell_size.width, cell_size.height) == (1, 1)
                return nothing
            end

            nested_test("!cell_size") do
                @test_throws "too low cell_size.width: 0.0\nis not above: 0" heatmap_data_size(
                    graph;
                    cell_size = MaybeFloatSize(; width = 0.0, height = 1.0),
                )
                return nothing
            end

            nested_test("!data_size") do
                @test_throws "too low data_size.width: 5\nis not above: 5" heatmap_cell_size(
                    graph;
                    data_size = PixelSize(5, 10),
                )
                return nothing
            end
        end
    end

    # The values aren't clamped to the color scale's range, since the color axis caps the colors at it.
    nested_test("unclamped") do
        graph.configuration.entries.colors.scale.minimum = 2
        graph.configuration.entries.colors.scale.maximum = 9
        figure = graph.fig
        heatmap = only(trace for trace in figure.data if trace[:type] == "heatmap")
        columns = JSON.parse(decoded_binary_array(JSON.json(heatmap[:z])))
        @test extrema(value for column in columns for value in column if value !== nothing) == (0, 11)
        @test (figure.layout[:coloraxis][:cmin], figure.layout[:coloraxis][:cmax]) == (2, 9)
        return nothing
    end

    # A heatmap has no axes, so every field of its configuration is relevant.
    nested_test("relevant_fields") do
        @test is_relevant_field(graph.configuration; path = "rows.ticks_font.size")
        return nothing
    end

    nested_test("fields") do
        fields = entries_matrix_fields(graph)
        @test fields.data.values === graph.data.entries
        @test fields.data.entities === graph.data.cells
        @test fields.data.rows_entities === graph.data.rows.entities
        @test fields.data.columns_entities === graph.data.columns.entities
        @test fields.configuration.scale === graph.configuration.entries.colors.scale
        @test fields.configuration.colors === graph.configuration.entries.colors

        annotation = AnnotationData(; values = VectorValuesData(; vector = [1, 0.5, 0], title = "score"))
        @test add_rows_annotation!(graph, annotation) == 1
        @test graph.data.rows.annotations[1] === annotation
        fields = rows_annotations_colors_vector_fields(graph; index = 1)
        @test fields.data.values === annotation.values
        @test fields.data.entities === graph.data.rows.entities
        @test fields.configuration.colors === annotation.colors

        @test add_rows_annotation!(graph) == 2
        rows_annotations_colors_vector_fields(graph; index = 2).data.values.vector = [0, 1, 0]
        @test graph.data.rows.annotations[2].values.vector == [0, 1, 0]

        annotation = AnnotationData(; values = VectorValuesData(; vector = [1, 0.5, 0, 1], title = "score"))
        @test add_columns_annotation!(graph, annotation) == 1
        @test graph.data.columns.annotations[1] === annotation
        fields = columns_annotations_colors_vector_fields(graph; index = 1)
        @test fields.data.values === annotation.values
        @test fields.data.entities === graph.data.columns.entities
        @test fields.configuration.colors === annotation.colors

        @test add_columns_annotation!(graph) == 2
        columns_annotations_colors_vector_fields(graph; index = 2).data.values.vector = [0, 1, 0, 1]
        @test graph.data.columns.annotations[2].values.vector == [0, 1, 0, 1]

        for (fields, values, entities) in (
            (rows_groups_vector_data_fields(graph), graph.data.rows.arrangement.groups, graph.data.rows.entities),
            (rows_subgroups_vector_data_fields(graph), graph.data.rows.arrangement.subgroups, graph.data.rows.entities),
            (rows_order_by_vector_data_fields(graph), graph.data.rows.arrangement.order_by, graph.data.rows.entities),
            (
                columns_groups_vector_data_fields(graph),
                graph.data.columns.arrangement.groups,
                graph.data.columns.entities,
            ),
            (
                columns_subgroups_vector_data_fields(graph),
                graph.data.columns.arrangement.subgroups,
                graph.data.columns.entities,
            ),
            (
                columns_order_by_vector_data_fields(graph),
                graph.data.columns.arrangement.order_by,
                graph.data.columns.entities,
            ),
        )
            @test fields.values === values
            @test fields.entities === entities
        end

        @test rows_arrangement(graph) === graph.data.rows.arrangement
        @test columns_arrangement(graph) === graph.data.columns.arrangement
        @test rows_entities(graph) === graph.data.rows.entities
        @test columns_entities(graph) === graph.data.columns.entities

        # The names `Clustering.hclust` knows the linkages and the branch orders by.
        hclust_linkage = SomeGraphs.Heatmaps.hclust_linkage
        hclust_branchorder = SomeGraphs.Heatmaps.hclust_branchorder
        @test hclust_linkage(some_graphs_value(SingleLinkage)) == :single
        @test hclust_linkage(some_graphs_value(AverageLinkage)) == :average
        @test hclust_linkage(some_graphs_value(CompleteLinkage)) == :complete
        @test hclust_linkage(some_graphs_value(WardLinkage)) == :ward
        @test hclust_linkage(some_graphs_value(WardPreSquaredLinkage)) == :ward_presquared
        @test hclust_branchorder(some_graphs_value(RCompatibleTreeReorder)) == :r
        @test hclust_branchorder(some_graphs_value(GruvaeusWainerTreeReorder)) == :gruvaeus_wainer
        @test hclust_branchorder(some_graphs_value(BandedAntiRobinsonTreeReorder)) == :banded_anti_robinson

        for (side, data, configuration, placement) in (
            (rows_side(graph), graph.data.rows, graph.configuration.rows, graph_placement(graph).rows),
            (columns_side(graph), graph.data.columns, graph.configuration.columns, graph_placement(graph).columns),
        )
            @test side_data(side) === data
            @test side_configuration(side) === configuration
            @test side_placement(side).order == placement.order
            @test side_placement(side).hclust === placement.hclust === nothing
        end
        return nothing
    end

    nested_test("invalid") do
        nested_test("fixed") do
            graph.configuration.entries.colors.fixed = "black"
            @test_throws "ArgumentError: can't specify heatmap graph.configuration.entries.colors.fixed" validate(
                ValidationContext(["graph"]),
                graph,
            )
        end

        nested_test("same") do
            nested_test("both") do
                graph.configuration.rows.order_source = SameOrder
                graph.configuration.columns.tree_source = SameTree
                @test_throws chomp("""
                                   can't specify both heatmap graph.configuration.rows.order_source: SameOrder
                                   and heatmap graph.configuration.columns.tree_source: SameTree
                                   """) validate(ValidationContext(["graph"]), graph)
            end

            nested_test("rectangle") do
                graph.configuration.rows.order_source = SameOrder
                @test_throws chomp("""
                                   can't specify heatmap graph.configuration.rows.order_source: SameOrder
                                   for a non-square matrix: 3 rows x 4 columns
                                   """) validate(ValidationContext(["graph"]), graph)
            end

            nested_test("tree") do
                graph = heatmap_graph(; entries = MatrixValuesData(; matrix = [
                    0 1 2;
                    7 6 5;
                    8 9 10;
                ]))
                graph.configuration.rows.dendogram_size = 40

                nested_test("explicit") do
                    graph.configuration.rows.tree_source = SameTree
                    @test_throws chomp("""
                                       can't specify heatmap graph.configuration.rows.tree_source: SameTree
                                       without a tree for the columns
                                       """) validate(ValidationContext(["graph"]), graph)
                end

                nested_test("inferred") do
                    graph.configuration.rows.order_source = SameOrder
                    @test_throws chomp("""
                                       can't specify heatmap graph.configuration.rows.tree_source: SameTree
                                       without a tree for the columns
                                       """) validate(ValidationContext(["graph"]), graph)
                end
            end

            # A side copying the other one is cut as the side it copies.
            nested_test("include_hidden") do
                graph = heatmap_graph(; entries = MatrixValuesData(; matrix = [
                    0 1 2;
                    7 6 5;
                    8 9 10;
                ]))
                graph.configuration.columns.include_hidden = false

                nested_test("order") do
                    graph.configuration.columns.order_source = SameOrder
                    @test_throws chomp("""
                                       can't specify heatmap graph.configuration.columns.include_hidden
                                       for graph.configuration.columns.order_source: SameOrder
                                       """) validate(ValidationContext(["graph"]), graph)
                end

                nested_test("tree") do
                    graph.configuration.rows.dendogram_size = 40
                    graph.configuration.columns.tree_source = SameTree
                    @test_throws chomp("""
                                       can't specify heatmap graph.configuration.columns.include_hidden
                                       for graph.configuration.columns.tree_source: SameTree
                                       """) validate(ValidationContext(["graph"]), graph)
                end
            end
        end

        nested_test("slant") do
            nested_test("mixed") do
                graph.configuration.rows.order_source = SlantedOrder
                graph.configuration.columns.order_source = SlantedPreSquaredOrder
                @test_throws chomp("""
                                   can't specify heatmap graph.configuration.rows.order_source: SlantedOrder
                                   with graph.configuration.columns.order_source: SlantedPreSquaredOrder
                                   for the same graph.data.entries.matrix
                                   """) validate(ValidationContext(["graph"]), graph)
            end

            nested_test("same") do
                graph = heatmap_graph(; entries = MatrixValuesData(; matrix = [
                    0 1 2;
                    7 6 5;
                    8 9 10;
                ]))
                graph.data.rows.arrangement.arrange_by = [1 2; 3 4; 5 6]
                graph.configuration.rows.order_source = SlantedOrder
                graph.configuration.columns.order_source = SameOrder
                @test_throws chomp("""
                                   can't specify heatmap graph.data.rows.arrangement.arrange_by
                                   for graph.configuration.rows.order_source: SlantedOrder
                                   with graph.configuration.columns.order_source: SameOrder
                                   """) validate(ValidationContext(["graph"]), graph)
            end

            nested_test("cycle") do
                graph = heatmap_graph(; entries = MatrixValuesData(; matrix = [
                    0 1 2;
                    7 6 5;
                    8 9 10;
                ]))
                graph.configuration.rows.order_source = SlantedOrder
                graph.configuration.columns.tree_source = SameTree

                nested_test("order_tree") do
                    graph.configuration.rows.tree_source = OrderTree
                    graph.data.columns.entities.order = [3, 2, 1]
                    @test_throws chomp("""
                                       can't specify heatmap graph.configuration.columns.tree_source: SameTree
                                       with graph.configuration.columns.order_source: GivenOrder
                                       for graph.configuration.rows.tree_source: OrderTree
                                       with graph.configuration.rows.order_source: SlantedOrder
                                       """) validate(ValidationContext(["graph"]), graph)
                end

                nested_test("given_tree_order") do
                    graph.configuration.rows.tree_source = ClusteredTree
                    graph.configuration.columns.order_source = GivenTreeOrder
                    @test_throws chomp("""
                                       can't specify heatmap graph.configuration.columns.tree_source: SameTree
                                       with graph.configuration.columns.order_source: GivenTreeOrder
                                       for graph.configuration.rows.tree_source: ClusteredTree
                                       with graph.configuration.rows.order_source: SlantedOrder
                                       """) validate(ValidationContext(["graph"]), graph)
                end
            end

            nested_test("pre_squared") do
                nested_test("entries") do
                    graph = heatmap_graph(; entries = MatrixValuesData(; matrix = [
                        0 1 2;
                        7 -6 5;
                    ]))
                    graph.configuration.rows.order_source = SlantedPreSquaredOrder
                    @test_throws chomp("""
                                       too low graph.data.entries.matrix[2, 2]: -6
                                       is not at least: 0
                                       when using graph.configuration.rows.order_source: SlantedPreSquaredOrder
                                       """) validate(ValidationContext(["graph"]), graph)
                end

                # With a log color scale, the logs of the entries must not be negative.
                nested_test("log") do
                    graph = heatmap_graph(; entries = MatrixValuesData(; matrix = [
                        1 2 4;
                        8 0.5 2;
                    ]))
                    graph.configuration.entries.colors.scale.log_base = Log2Base
                    graph.configuration.rows.order_source = SlantedPreSquaredOrder
                    @test_throws chomp("""
                                       too low log2(graph.data.entries.matrix[2, 2] +
                                       graph.configuration.entries.colors.scale.log_regularization): -1.0
                                       is not at least: 0
                                       when using graph.configuration.rows.order_source: SlantedPreSquaredOrder
                                       """) validate(ValidationContext(["graph"]), graph)
                end

                nested_test("arrange_by") do
                    graph.data.rows.arrangement.arrange_by = [1 2; 3 -4; 5 6]
                    graph.configuration.rows.order_source = SlantedPreSquaredOrder
                    @test_throws chomp("""
                                       too low graph.data.rows.arrangement.arrange_by[2, 2]: -4
                                       is not at least: 0
                                       when using graph.configuration.rows.order_source: SlantedPreSquaredOrder
                                       """) validate(ValidationContext(["graph"]), graph)
                end
            end
        end

        nested_test("groups") do
            graph.data.rows.arrangement.groups.vector = [1, 2, 2]
            graph.configuration.rows.groups_gap = 0
            @test_throws chomp("no effect for specified graph.data.rows.arrangement.groups.vector") validate(
                ValidationContext(["graph"]),
                graph,
            )
        end

        nested_test("categorical") do
            graph.configuration.entries.colors.palette = Dict("Foo" => "red", "Bar" => "green")
            message = "ArgumentError: can't specify heatmap categorical graph.configuration.entries.colors.palette"
            @test_throws message validate(ValidationContext(["graph"]), graph)
        end

        nested_test("annotation") do
            push!(
                graph.data.rows.annotations,
                AnnotationData(; values = VectorValuesData(; vector = ["red", "green", "Oobleck"])),
            )
            @test_throws "ArgumentError: invalid graph.data.rows.annotations[1].values.vector[3]: Oobleck" validate(
                ValidationContext(["graph"]),
                graph,
            )
        end

        nested_test("~annotations_order") do
            push!(graph.data.rows.annotations, AnnotationData(; values = VectorValuesData(; vector = [1, 0.5, 0])))
            graph.data.rows.annotations_order = [1, 2]
            @test_throws chomp("""
                               ArgumentError: invalid length of graph.data.rows.annotations_order: 2
                               is different from length of graph.data.rows.annotations: 1
                               """) validate(ValidationContext(["graph"]), graph)
        end

        nested_test("!annotation") do
            push!(graph.data.rows.annotations, AnnotationData())
            @test_throws "ArgumentError: must specify graph.data.rows.annotations[1].values.vector" validate(
                ValidationContext(["graph"]),
                graph,
            )
        end

        nested_test("!entries") do
            graph.data.entries.matrix = nothing
            @test_throws "ArgumentError: must specify graph.data.entries.matrix" validate(
                ValidationContext(["graph"]),
                graph,
            )
        end

        nested_test("~entries") do
            nested_test("rows") do
                graph.data.entries.matrix = zeros(Float32, 0, 3)
                @test_throws "ArgumentError: empty matrix graph.data.entries.matrix size: (0, 3)" validate(
                    ValidationContext(["graph"]),
                    graph,
                )
            end

            nested_test("columns") do
                graph.data.entries.matrix = zeros(Float32, 3, 0)
                @test_throws "ArgumentError: empty matrix graph.data.entries.matrix size: (3, 0)" validate(
                    ValidationContext(["graph"]),
                    graph,
                )
            end
        end

        nested_test("~names") do
            graph.data.rows.entities.names = ["X", "Y"]
            @test_throws chomp("""
                               ArgumentError: invalid length of graph.data.rows.entities.names: 2
                               is different from length of graph.data.entries.matrix.rows: 3
                               """) validate(ValidationContext(["graph"]), graph)
        end

        nested_test("mask") do
            nested_test("!rows") do
                graph.data.rows.entities.mask = [false, false, false]
                @test_throws "ArgumentError: all entries hidden by graph.data.rows.entities.mask" validate(
                    ValidationContext(["graph"]),
                    graph,
                )
            end

            nested_test("~rows") do
                graph.data.rows.entities.mask = [true, false]
                @test_throws chomp("""
                                   ArgumentError: invalid length of graph.data.rows.entities.mask: 2
                                   is different from length of graph.data.entries.matrix.rows: 3
                                   """) validate(ValidationContext(["graph"]), graph)
            end
        end

        nested_test("~cells") do
            graph.data.cells.hover_lines = [fill("H", 2, 2)]
            @test_throws chomp("""
                               ArgumentError: invalid size of graph.data.cells.hover_lines[1]: (2, 2)
                               is different from size of graph.data.entries.matrix: (3, 4)
                               """) validate(ValidationContext(["graph"]), graph)
        end

        nested_test("finite") do
            nested_test("entries") do
                graph.data.entries.matrix = Float32[0 1 2 3; 7 6 NaN 4; 8 9 10 11]
                @test_throws "ArgumentError: non-finite graph.data.entries.matrix[2, 3]: NaN" validate(
                    ValidationContext(["graph"]),
                    graph,
                )
            end

            nested_test("arrange_by") do
                graph.data.rows.arrangement.arrange_by = Float32[0 1; 2 Inf; 4 5]
                @test_throws "ArgumentError: non-finite graph.data.rows.arrangement.arrange_by[2, 2]: Inf" validate(
                    ValidationContext(["graph"]),
                    graph,
                )
            end

            nested_test("groups") do
                graph.data.rows.arrangement.groups.vector = Float32[1, 1, NaN]
                @test_throws "ArgumentError: non-finite graph.data.rows.arrangement.groups.vector[3]: NaN" validate(
                    ValidationContext(["graph"]),
                    graph,
                )
            end

            nested_test("annotation") do
                graph.data.rows.annotations =
                    [AnnotationData(; values = VectorValuesData(; vector = Float32[1, -Inf, 0]))]
                @test_throws "ArgumentError: non-finite graph.data.rows.annotations[1].values.vector[2]: -Inf" validate(
                    ValidationContext(["graph"]),
                    graph,
                )
            end
        end

        nested_test("filled") do
            graph.configuration.rows.dendogram_line.is_filled = true
            @test_throws chomp("""
                               can't specify heatmap graph.configuration.rows.dendogram_line.is_filled
                               """) validate(ValidationContext(["graph"]), graph)
        end

        nested_test("width") do
            graph.configuration.rows.dendogram_line.width = 1
            @test_throws chomp("""
                               can't specify heatmap graph.configuration.rows.dendogram_line.*
                               without graph.configuration.rows.dendogram_size
                               """) validate(ValidationContext(["graph"]), graph)
        end

        # A size of 0 (the default) shows no dendogram, and a negative size is an error.
        nested_test("dendogram_size") do
            graph.configuration.rows.dendogram_size = -1
            @test_throws chomp("""
                               too low graph.configuration.rows.dendogram_size: -1
                               is not at least: 0
                               """) validate(ValidationContext(["graph"]), graph)
        end

        nested_test("layout") do
            distances = pairwise(Euclidean(), graph.data.entries.matrix; dims = 2)

            nested_test("linkage") do
                graph.configuration.columns.linkage = CompleteLinkage

                nested_test("()") do
                    @test_throws chomp("""
                                       can't specify heatmap graph.configuration.columns.linkage
                                       without graph.configuration.columns.tree_source: ClusteredTree or OrderTree
                                       """) validate(ValidationContext(["graph"]), graph)
                end

                nested_test("hclust") do
                    graph.data.columns.arrangement.hclust = hclust(distances)
                    @test_throws chomp("""
                                       can't specify heatmap graph.configuration.columns.linkage
                                       without graph.configuration.columns.tree_source: ClusteredTree or OrderTree
                                       """) validate(ValidationContext(["graph"]), graph)
                end
            end

            nested_test("metric") do
                graph.configuration.columns.metric = EuclideanMetric
                @test_throws chomp("""
                                   can't specify heatmap graph.configuration.columns.metric
                                   without graph.configuration.columns.tree_source: ClusteredTree or OrderTree
                                   """) validate(ValidationContext(["graph"]), graph)
            end

            nested_test("hclust") do
                nested_test("missing") do
                    graph.configuration.columns.tree_source = GivenTree
                    graph.configuration.columns.dendogram_size = 40
                    @test_throws chomp("""
                                       must specify heatmap graph.data.columns.arrangement.hclust
                                       for graph.configuration.columns.tree_source: GivenTree
                                       """) validate(ValidationContext(["graph"]), graph)
                end

                nested_test("clustered") do
                    graph.data.columns.arrangement.hclust = hclust(distances)
                    graph.configuration.columns.tree_source = ClusteredTree
                    @test_throws chomp("""
                                       can't specify heatmap graph.data.columns.arrangement.hclust
                                       for graph.configuration.columns.tree_source: ClusteredTree
                                       """) validate(ValidationContext(["graph"]), graph)
                end
            end

            nested_test("order") do
                nested_test("missing") do
                    graph.configuration.columns.order_source = GivenOrder
                    @test_throws chomp("""
                                       must specify heatmap graph.data.columns.entities.order
                                       or graph.data.columns.arrangement.order_by.vector
                                       for graph.configuration.columns.order_source: GivenOrder
                                       """) validate(ValidationContext(["graph"]), graph)
                end

                nested_test("entry") do
                    graph.data.columns.entities.order = collect(1:4)
                    graph.configuration.columns.order_source = EntryOrder
                    @test_throws chomp("""
                                       can't specify heatmap graph.data.columns.entities.order
                                       for graph.configuration.columns.order_source: EntryOrder
                                       """) validate(ValidationContext(["graph"]), graph)
                end
            end

            nested_test("order_by") do
                graph.data.columns.arrangement.order_by.vector = [4, 3, 2, 1]

                nested_test("entry") do
                    graph.configuration.columns.order_source = EntryOrder
                    @test_throws chomp("""
                                       can't specify heatmap graph.data.columns.arrangement.order_by.vector
                                       for graph.configuration.columns.order_source: EntryOrder
                                       """) validate(ValidationContext(["graph"]), graph)
                end

                nested_test("order") do
                    graph.data.columns.entities.order = collect(1:4)
                    @test_throws (
                        "can't specify heatmap graph.data.columns.arrangement.order_by.vector" *
                        " with columns.entities.order"
                    ) validate(ValidationContext(["graph"]), graph)
                end

                nested_test("~length") do
                    graph.data.columns.arrangement.order_by.vector = [3, 2, 1]
                    @test_throws chomp(
                        """
                        ArgumentError: invalid length of graph.data.columns.arrangement.order_by.vector: 3
                        is different from length of graph.data.entries.matrix.columns: 4
                        """,
                    ) validate(ValidationContext(["graph"]), graph)
                end

                nested_test("!numeric") do
                    graph.data.columns.arrangement.order_by.vector = ["D", "C", "B", "A"]
                    @test_throws "ArgumentError: non-numeric graph.data.columns.arrangement.order_by.vector" validate(
                        ValidationContext(["graph"]),
                        graph,
                    )
                end

                nested_test("!finite") do
                    graph.data.columns.arrangement.order_by.vector = Float32[4, 3, NaN, 1]
                    message = "ArgumentError: non-finite graph.data.columns.arrangement.order_by.vector[3]: NaN"
                    @test_throws message validate(ValidationContext(["graph"]), graph)
                end

                nested_test("title") do
                    graph.data.columns.arrangement.order_by.title = "rank"
                    @test_throws "can't specify heatmap graph.data.columns.arrangement.order_by.title" validate(
                        ValidationContext(["graph"]),
                        graph,
                    )
                end
            end

            nested_test("tree_order") do
                graph.configuration.columns.order_source = GivenTreeOrder
                @test_throws chomp("""
                                   can't specify heatmap graph.configuration.columns.order_source: GivenTreeOrder
                                   for graph.configuration.columns.tree_source: ClusteredTree
                                   """) validate(ValidationContext(["graph"]), graph)
            end

            nested_test("tree_reorder") do
                graph.configuration.columns.order_source = GruvaeusWainerTreeReorder

                nested_test("given") do
                    graph.data.columns.arrangement.hclust = hclust(distances)
                    @test_throws chomp(
                        """
                        can't specify heatmap graph.configuration.columns.order_source: GruvaeusWainerTreeReorder
                        for graph.configuration.columns.tree_source: GivenTree
                        """,
                    ) validate(ValidationContext(["graph"]), graph)
                end

                nested_test("order") do
                    graph.configuration.columns.tree_source = OrderTree
                    @test_throws chomp(
                        """
                        can't specify heatmap graph.configuration.columns.order_source: GruvaeusWainerTreeReorder
                        for graph.configuration.columns.tree_source: OrderTree
                        """,
                    ) validate(ValidationContext(["graph"]), graph)
                end
            end

            nested_test("arrange_by") do
                graph.data.columns.arrangement.arrange_by = graph.data.entries.matrix

                nested_test("()") do
                    @test_throws "no effect for specified graph.data.columns.arrangement.arrange_by" validate(
                        ValidationContext(["graph"]),
                        graph,
                    )
                end

                nested_test("hclust") do
                    graph.data.columns.arrangement.hclust = hclust(distances)
                    @test_throws "no effect for specified graph.data.columns.arrangement.arrange_by" validate(
                        ValidationContext(["graph"]),
                        graph,
                    )
                end
            end
        end
    end

    nested_test("arrange") do
        nested_test("columns") do
            graph.configuration.columns.order_source = GruvaeusWainerTreeReorder

            nested_test("features") do
                # A different number of feature rows is allowed; only the reordered (columns) count must match.
                graph.data.columns.arrangement.arrange_by = Float32[1 2 3 4; 5 6 7 8]
                validate(ValidationContext(["graph"]), graph)
                return nothing
            end

            nested_test("mismatch") do
                graph.data.columns.arrangement.arrange_by = Float32[1 2 3; 4 5 6]
                @test_throws chomp("""
                                   ArgumentError: invalid columns count of graph.data.columns.arrangement.arrange_by: 3
                                   is different from length of graph.data.entries.matrix.columns: 4
                                   """) validate(ValidationContext(["graph"]), graph)
                return nothing
            end
        end

        nested_test("rows") do
            graph.configuration.rows.order_source = GruvaeusWainerTreeReorder

            nested_test("features") do
                # A different number of feature columns is allowed; only the reordered (rows) count must match.
                graph.data.rows.arrangement.arrange_by = Float32[1 2; 3 4; 5 6]
                validate(ValidationContext(["graph"]), graph)
                return nothing
            end

            nested_test("mismatch") do
                graph.data.rows.arrangement.arrange_by = Float32[1 2 3 4; 5 6 7 8]
                @test_throws chomp("""
                                   ArgumentError: invalid rows count of graph.data.rows.arrangement.arrange_by: 2
                                   is different from length of graph.data.entries.matrix.rows: 3
                                   """) validate(ValidationContext(["graph"]), graph)
                return nothing
            end
        end
    end

    nested_test("()") do
        test_html(graph, "heatmap.html")
        return nothing
    end

    nested_test("names") do
        graph.data.rows.entities.names = ["X", "Y", "Z"]

        nested_test("()") do
            graph.data.columns.entities.names = ["A", "B", "C", "D"]
            test_html(graph, "heatmap.names.html")
            return nothing
        end

        # Every other name is on the opposite side, so each has twice the room of an entry.
        nested_test("alternate") do
            graph.data.columns.entities.names = ["A", "B", "C", "D"]
            graph.configuration.rows.alternate_names = true
            graph.configuration.columns.alternate_names = true

            nested_test("()") do
                test_html(graph, "heatmap.names.alternate.html")
                return nothing
            end

            # The names on the opposite side are beyond the dendogram.
            nested_test("dendogram") do
                graph.configuration.rows.dendogram_size = 30
                graph.configuration.columns.dendogram_size = 30
                test_html(graph, "heatmap.names.alternate.dendogram.html")
                return nothing
            end

            # The side panel is beyond the names right of the rows.
            nested_test("legend") do
                graph.configuration.entries.colors.legend.show = true
                test_html(graph, "heatmap.names.alternate.legend.html")
                return nothing
            end

            nested_test("pixels") do
                graph.configuration.rows.dendogram_size = 30
                mismatches, n_patches =
                    pixels_mismatches(graph; from_size = PixelSize(700, 450), to_size = PixelSize(1300, 900))
                @test mismatches == []
                @test n_patches > 0
                return nothing
            end

            nested_test("~ticks") do
                graph.configuration.rows.show_ticks = false
                rows = "graph.configuration.rows"
                message = "can't specify $(rows).alternate_names w/o $(rows).show_ticks"
                @test_throws "ArgumentError: $(message)" validate(ValidationContext(["graph"]), graph)
            end
        end

        # The tick labels show the groups of the columns instead of their names.
        nested_test("groups") do
            graph.data.columns.entities.names = ["A", "B", "C", "D"]
            graph.data.columns.arrangement.groups.vector = ["P", "P", "Q", "Q"]
            graph.configuration.columns.ticks_source = GroupsTicks

            nested_test("()") do
                test_html(graph, "heatmap.names.groups.html")
                return nothing
            end

            # Labelled groups have an effect, so they need no gap. A whole number has no decimal point.
            nested_test("numbered") do
                graph.data.columns.arrangement.groups.vector = Float32[1.5, 1.5, 2, 2]
                graph.configuration.columns.groups_gap = 0
                test_html(graph, "heatmap.names.groups.numbered.html")
                return nothing
            end

            # A group gets a label for each run of its shown entries, and none if all its entries are hidden.
            nested_test("runs") do
                graph.data.columns.arrangement.groups.vector = ["P", "Q", "P", "R"]
                graph.data.columns.entities.mask = [true, true, true, false]
                test_html(graph, "heatmap.names.groups.runs.html")
                return nothing
            end

            # The ticks of the groups move with the gaps between them.
            nested_test("pixels") do
                mismatches, n_patches =
                    pixels_mismatches(graph; from_size = PixelSize(700, 450), to_size = PixelSize(1300, 900))
                @test mismatches == []
                @test n_patches > 0
                return nothing
            end

            nested_test("alternate") do
                graph.data.columns.arrangement.groups.vector = ["P", "Q", "Q", "R"]
                graph.configuration.columns.alternate_names = true

                nested_test("()") do
                    test_html(graph, "heatmap.names.groups.alternate.html")
                    return nothing
                end

                # The ticks on both sides move with the gaps.
                nested_test("pixels") do
                    mismatches, n_patches =
                        pixels_mismatches(graph; from_size = PixelSize(700, 450), to_size = PixelSize(1300, 900))
                    @test mismatches == []
                    @test n_patches > 0
                    return nothing
                end
            end

            # A single label has none on the far side, so the side has no far axis.
            nested_test("single") do
                graph.data.columns.arrangement.groups.vector = ["P", "P", "P", "P"]
                graph.configuration.columns.alternate_names = true
                test_html(graph, "heatmap.names.groups.single.html")
                return nothing
            end

            nested_test("~ticks") do
                graph.configuration.columns.show_ticks = false
                columns = "graph.configuration.columns"
                message = "can't specify $(columns).ticks_source: GroupsTicks w/o $(columns).show_ticks"
                @test_throws "ArgumentError: $(message)" validate(ValidationContext(["graph"]), graph)
            end

            nested_test("!groups") do
                graph.data.columns.arrangement.groups.vector = nothing
                message =
                    "can't specify heatmap graph.configuration.columns.ticks_source: GroupsTicks\n" *
                    "without graph.data.columns.arrangement.groups.vector"
                @test_throws "ArgumentError: $(message)" validate(ValidationContext(["graph"]), graph)
            end

            # The labels of the groups don't show the subgroups.
            nested_test("subgroups") do
                graph.data.columns.arrangement.subgroups.vector = ["S", "T", "T", "T"]
                message = "no effect for specified graph.data.columns.arrangement.subgroups.vector"
                @test_throws "ArgumentError: $(message)" validate(ValidationContext(["graph"]), graph)
            end
        end

        # A run of a subgroup also ends where the run of its group ends.
        nested_test("subgroups") do
            graph.data.columns.entities.names = ["A", "B", "C", "D"]
            graph.data.columns.arrangement.groups.vector = [1, 1, 2, 2]
            graph.data.columns.arrangement.subgroups.vector = ["S", "S", "S", "T"]
            graph.configuration.columns.ticks_source = SubgroupsTicks

            nested_test("()") do
                test_html(graph, "heatmap.names.subgroups.html")
                return nothing
            end

            nested_test("!subgroups") do
                graph.data.columns.arrangement.subgroups.vector = nothing
                message =
                    "can't specify heatmap graph.configuration.columns.ticks_source: SubgroupsTicks\n" *
                    "without graph.data.columns.arrangement.subgroups.vector"
                @test_throws "ArgumentError: $(message)" validate(ValidationContext(["graph"]), graph)
            end
        end

        # Each side's names and title have their own sizes, and the margins follow them.
        nested_test("fonts") do
            graph.data.figure_title = "Fonts"
            graph.data.columns.entities.names = ["A", "B", "C", "D"]
            graph.configuration.figure.title_font.size = 30
            graph.configuration.rows.title = "Rows"
            graph.configuration.rows.ticks_font.size = 8
            graph.configuration.rows.title_font.size = 10
            graph.configuration.columns.title = "Columns"
            graph.configuration.columns.ticks_font.size = 20
            graph.configuration.columns.title_font.size = 24

            nested_test("()") do
                test_html(graph, "heatmap.names.fonts.html")
                return nothing
            end

            # Bold and italic texts take the widths of their Lato face.
            nested_test("styled") do
                graph.configuration.figure.title_font.is_bold = true
                graph.configuration.rows.ticks_font.is_italic = true
                graph.configuration.rows.title_font.is_bold = true
                graph.configuration.columns.ticks_font.is_bold = true
                graph.configuration.columns.ticks_font.is_italic = true
                graph.configuration.columns.title_font.is_italic = true
                test_html(graph, "heatmap.names.fonts.styled.html")
                return nothing
            end

            # The margins hold every line of the figure's and the axes' titles.
            nested_test("lines") do
                graph.data.figure_title = "Fonts<br>Of<BR>Lines<br/>Unbroken"
                graph.configuration.rows.title = "Rows<br>Title"
                graph.configuration.columns.title = "Columns<br>Title"
                test_html(graph, "heatmap.names.fonts.lines.html")
                return nothing
            end

            nested_test("!ticks_font_size") do
                graph.configuration.rows.ticks_font.size = 0
                @test_throws chomp("""
                                   ArgumentError: too low graph.configuration.rows.ticks_font.size: 0
                                   is not above: 0
                                   """) validate(ValidationContext(["graph"]), graph)
            end

            nested_test("!title_font_size") do
                graph.configuration.figure.title_font.size = 0
                @test_throws chomp("""
                                   ArgumentError: too low graph.configuration.figure.title_font.size: 0
                                   is not above: 0
                                   """) validate(ValidationContext(["graph"]), graph)
            end
        end

        # Naming one side alone is normal when the other has too many entries to label.
        nested_test("rows") do
            test_html(graph, "heatmap.names.rows.html")
            return nothing
        end

        # A side holding too many entries to label still names them in the hovers.
        nested_test("ticks") do
            graph.data.columns.entities.names = ["A", "B", "C", "D"]
            graph.configuration.columns.show_ticks = false
            test_html(graph, "heatmap.names.ticks.html")
            return nothing
        end

        nested_test("angle") do
            graph.data.columns.entities.names = ["A", "B", "C", "D"]
            graph.configuration.columns.ticks_angle = 90

            nested_test("()") do
                test_html(graph, "heatmap.names.angle.html")
                return nothing
            end

            nested_test("invalid") do
                graph.configuration.columns.ticks_angle = 91
                @test_throws chomp("""
                                   too high graph.configuration.columns.ticks_angle: 91.0
                                   is not at most: 90
                                   """) validate(ValidationContext(["graph"]), graph)
            end
        end
    end

    nested_test("gaps") do
        graph.data.rows.entities.names = ["X", "Y", "Z"]
        graph.data.columns.entities.names = ["A", "B", "C", "D"]
        graph.data.columns.arrangement.groups.vector = [1, 1, 2, 2]

        # The default gap is 5 pixels wide.
        nested_test("()") do
            test_html(graph, "heatmap.gaps.html")
            return nothing
        end

        nested_test("wide") do
            graph.configuration.columns.groups_gap = 50
            test_html(graph, "heatmap.gaps.wide.html")
            return nothing
        end

        # A gap's width in pixels becomes a width in data units, so that the entries (each 1 unit wide) and the gaps
        # fill the axis: 4 entries and a gap of 5 pixels on 105 pixels give each entry 25 pixels, so the gap is 0.2.
        nested_test("positions") do
            gap_pixels_per_entry = SomeGraphs.Heatmaps.entries_gap_pixels(
                [1, 2, 3, 4],
                [1, 1, 2, 2],
                nothing,
                some_graphs_value(graph.configuration.columns),
            )
            @test gap_pixels_per_entry == [0, 0, 5, 0]
            gap_per_entry = SomeGraphs.Heatmaps.entries_gaps(gap_pixels_per_entry; pixel_length = 105)
            @test gap_per_entry == Float32[0, 0, 0.2, 0]
            @test SomeGraphs.Heatmaps.entries_centers(gap_per_entry) == Float32[1, 2, 3.2, 4.2]
            return nothing
        end

        # A single group has no boundaries, so there is no gap.
        nested_test("single") do
            graph.data.columns.arrangement.groups.vector = [1, 1, 1, 1]
            test_html(graph, "heatmap.gaps.single.html")
            return nothing
        end

        nested_test("invalid") do
            nested_test("gap") do
                graph.configuration.columns.groups_gap = -1
                @test_throws chomp("""
                                   too low graph.configuration.columns.groups_gap: -1
                                   is not at least: 0
                                   """) validate(ValidationContext(["graph"]), graph)
            end
        end
    end

    nested_test("flip") do
        graph.data.rows.entities.names = ["X", "Y", "Z"]
        graph.data.columns.entities.names = ["A", "B", "C", "D"]
        graph.data.columns.arrangement.groups.vector = [1, 1, 2, 2]
        graph.data.columns.arrangement.subgroups.vector = ["P", "Q", "Q", "R"]
        graph.configuration.columns.subgroups_gap = 1
        graph.data.columns.arrangement.arrange_by = Float32[1 2 3 4; 5 6 7 8]
        graph.configuration.columns.order_source = GruvaeusWainerTreeReorder
        graph.data.cells.hover_lines = [[
            "XA" "XB" "XC" "XD";
            "YA" "YB" "YC" "YD";
            "ZA" "ZB" "ZC" "ZD";
        ]]

        nested_test("()") do
            test_html(flip_graph_axes(graph), "heatmap.flip.html")
            return nothing
        end

        nested_test("!") do
            flip_graph_axes!(graph)
            test_html(graph, "heatmap.flip!.html")
            return nothing
        end

        # A line of values is flipped as the matrix of the entries is.
        nested_test("values") do
            push!(graph.data.cells.hover_lines, MatrixHoverValues(; values = graph.data.entries.matrix, title = "V"))
            flipped = flip_graph_axes(graph)
            @test hover_lines_texts(some_graphs_value(flipped.data.cells.hover_lines)) ==
                  permutedims(hover_lines_texts(some_graphs_value(graph.data.cells.hover_lines)))
            return nothing
        end
    end

    nested_test("origin") do
        nested_test("bottom_left") do
            graph.configuration.origin = HeatmapBottomLeft
            test_html(graph, "heatmap.bottom_left.html")
            return nothing
        end

        nested_test("bottom_right") do
            graph.configuration.origin = HeatmapBottomRight
            test_html(graph, "heatmap.bottom_right.html")
            return nothing
        end

        nested_test("top_left") do
            graph.configuration.origin = HeatmapTopLeft
            test_html(graph, "heatmap.top_left.html")
            return nothing
        end

        nested_test("top_right") do
            graph.configuration.origin = HeatmapTopRight
            test_html(graph, "heatmap.top_right.html")
            return nothing
        end
    end

    nested_test("log") do
        for (log_name, log_base) in (("log10", Log10Base), ("log2", Log2Base))
            nested_test(log_name) do
                graph.configuration.entries.colors.scale.log_base = log_base
                graph.configuration.entries.colors.scale.log_regularization = 1

                nested_test("()") do
                    test_html(graph, "heatmap.$(log_name).html")
                    return nothing
                end

                nested_test("legend") do
                    graph.configuration.entries.colors.legend.show = true
                    test_html(graph, "heatmap.$(log_name).legend.html")
                    return nothing
                end
            end
        end
    end

    nested_test("legend") do
        graph.configuration.entries.colors.legend.show = true
        test_html(graph, "heatmap.legend.html")
        return nothing
    end

    nested_test("annotations") do
        graph.data.rows.annotations = [
            AnnotationData(;
                values = VectorValuesData(; vector = ["yes", "maybe", "no"], title = "is"),
                colors = ColorsConfiguration(;
                    palette = Dict("yes" => "black", "maybe" => "darkgray", "no" => "lightgray"),
                ),
            ),
        ]
        graph.data.columns.annotations =
            [AnnotationData(; values = VectorValuesData(; vector = [1, 0.5, 0, 1], title = "score"))]

        nested_test("()") do
            test_html(graph, "heatmap.annotations.html")
            return nothing
        end

        # A legend taller than the plot is split into columns, and only the first has the title.
        nested_test("columns") do
            graph.data.columns.annotations = [
                AnnotationData(;
                    values = VectorValuesData(; vector = ["A", "B", "C", "D"], title = "letter"),
                    colors = ColorsConfiguration(;
                        palette = OrderedDict("A" => "red", "B" => "green", "C" => "blue", "D" => "black"),
                    ),
                ),
            ]
            graph.data.columns.annotations[1].colors.legend.show = true
            graph.data.columns.annotations[1].colors.legend.font.size = 30
            graph.configuration.figure.size.height = 150
            test_html(graph, "heatmap.annotations.columns.html")
            return nothing
        end

        nested_test("automatic") do
            graph.data.rows.annotations[1].colors.palette = AutomaticColors()
            graph.data.rows.annotations[1].colors.legend.show = true

            nested_test("()") do
                test_html(graph, "heatmap.annotations.automatic.html")
                return nothing
            end

            # The empty value is drawn in the empty color, and has no legend entry.
            nested_test("empty") do
                graph.data.rows.annotations[1].values = VectorValuesData(; vector = ["yes", "", "no"], title = "is")

                nested_test("()") do
                    test_html(graph, "heatmap.annotations.automatic.empty.html")
                    return nothing
                end

                nested_test("!color") do
                    graph.data.rows.annotations[1].colors.palette = AutomaticColors(; empty_color = nothing)
                    @test_throws chomp("""
                                       ArgumentError: empty graph.data.rows.annotations[1].values.vector[2]
                                       for graph.data.rows.annotations[1].colors.palette.empty_color: nothing
                                       """) graph.fig
                    return nothing
                end

                # Without an empty color, a hidden row may have an empty value.
                nested_test("hidden") do
                    graph.data.rows.annotations[1].colors.palette = AutomaticColors(; empty_color = nothing)
                    graph.data.rows.entities.mask = [true, false, true]
                    test_html(graph, "heatmap.annotations.automatic.empty.hidden.html")
                    return nothing
                end
            end
        end

        # Each side's annotations have their own font, whatever the font of the names they line up with.
        nested_test("annotations_font") do
            graph.configuration.rows.annotations_font = FontConfiguration(; size = 16, is_bold = false)
            graph.configuration.columns.annotations_font = FontConfiguration(; size = 10, is_italic = true)
            test_html(graph, "heatmap.annotations.annotations_font.html")
            return nothing
        end

        nested_test("ticks_angle") do
            nested_test("straight") do
                graph.configuration.rows.ticks_angle = 90
                graph.configuration.columns.ticks_angle = 0
                test_html(graph, "heatmap.annotations.ticks_angle.straight.html")
                return nothing
            end

            nested_test("rising") do
                graph.configuration.rows.ticks_angle = 45
                graph.configuration.columns.ticks_angle = -45
                test_html(graph, "heatmap.annotations.ticks_angle.rising.html")
                return nothing
            end

            nested_test("falling") do
                graph.configuration.rows.ticks_angle = -45
                graph.configuration.columns.ticks_angle = 45
                test_html(graph, "heatmap.annotations.ticks_angle.falling.html")
                return nothing
            end
        end

        nested_test("empty") do
            graph.data.rows.annotations[1].values.vector = ["yes", "", "no"]

            nested_test("()") do
                graph.data.rows.annotations[1].colors.palette =
                    Dict("yes" => "black", "" => "grey", "no" => "lightgray")
                test_html(graph, "heatmap.annotations.empty.html")
                return nothing
            end

            # The empty value is drawn in its color, but it isn't in the legend.
            nested_test("legend") do
                graph.data.rows.annotations[1].colors.palette =
                    Dict("yes" => "black", "" => "grey", "no" => "lightgray")
                graph.data.rows.annotations[1].colors.legend.show = true
                test_html(graph, "heatmap.annotations.empty.legend.html")
                return nothing
            end

            # A legend without entries isn't shown at all.
            nested_test("none") do
                graph.data.rows.annotations[1].values.vector = ["", "", ""]
                graph.data.rows.annotations[1].colors.palette = Dict("" => "grey")
                graph.data.rows.annotations[1].colors.legend.show = true
                test_html(graph, "heatmap.annotations.empty.none.html")
                return nothing
            end

            nested_test("no_color") do
                test_html(graph, "heatmap.annotations.empty.no_color.html")
                return nothing
            end
        end

        # The legend lists only the categories of the shown rows, in the order of the palette.
        nested_test("shown") do
            graph.data.rows.annotations[1].colors.palette =
                Dict("yes" => "black", "never" => "red", "maybe" => "darkgray", "no" => "lightgray", "nope" => "blue")
            graph.data.rows.annotations[1].colors.legend.show = true

            # A category of the palette which no row has isn't listed.
            nested_test("absent") do
                @test sort(legend_entries_names(graph)) == ["maybe", "no", "yes"]
                test_html(graph, "heatmap.annotations.shown.absent.html")
                return nothing
            end

            # A category which only hidden rows have isn't listed either.
            nested_test("hidden") do
                graph.data.rows.entities.mask = [true, false, true]
                @test sort(legend_entries_names(graph)) == ["no", "yes"]
                test_html(graph, "heatmap.annotations.shown.hidden.html")
                return nothing
            end
        end

        # A categorical palette may be a named vector, which draws the same as a dictionary.
        nested_test("named") do
            graph.data.rows.annotations[1].colors.palette =
                NamedArray(["black", "darkgray", "lightgray"], (["yes", "maybe", "no"],))
            test_html(graph, "heatmap.annotations.named.html")
            return nothing
        end

        # A continuous palette may be a vector of pairs.
        nested_test("pairs") do
            graph.data.columns.annotations[1].colors.palette = [0 => "blue", 1 => "red"]
            test_html(graph, "heatmap.annotations.pairs.html")
            return nothing
        end

        nested_test("log") do
            for (log_name, log_base) in (("log10", Log10Base), ("log2", Log2Base))
                nested_test(log_name) do
                    graph.data.columns.annotations[1].colors.scale.log_base = log_base
                    graph.data.columns.annotations[1].colors.scale.log_regularization = 1
                    graph.data.columns.annotations[1].colors.legend.show = true
                    test_html(graph, "heatmap.annotations.$(log_name).html")
                    return nothing
                end
            end
        end

        # Two annotations with the same range are colored on the same scale, whatever the ranges of their values.
        nested_test("range") do
            push!(
                graph.data.columns.annotations,
                AnnotationData(; values = VectorValuesData(; vector = [0.5, 0.6, 0.7, 0.5], title = "other score")),
            )
            for annotation in graph.data.columns.annotations
                annotation.colors.scale.minimum = 0.25
                annotation.colors.scale.maximum = 0.75
            end
            test_html(graph, "heatmap.annotations.range.html")
            return nothing
        end

        nested_test("arrangement") do
            push!(
                graph.data.columns.annotations,
                AnnotationData(; values = VectorValuesData(; vector = [0, 1, 1, 0], title = "mark")),
            )

            nested_test("()") do
                test_html(graph, "heatmap.annotations.arrangement.html")
                return nothing
            end

            nested_test("order") do
                graph.data.columns.annotations_order = [2, 1]
                test_html(graph, "heatmap.annotations.arrangement.order.html")
                return nothing
            end

            nested_test("is_shown") do
                graph.data.columns.annotations[1].is_shown = false
                test_html(graph, "heatmap.annotations.arrangement.is_shown.html")
                return nothing
            end
        end

        nested_test("dendogram") do
            graph.configuration.rows.order_source = GruvaeusWainerTreeReorder
            graph.configuration.rows.dendogram_size = 80
            graph.configuration.columns.dendogram_size = 80

            nested_test("()") do
                test_html(graph, "heatmap.annotations.dendogram.html")
                return nothing
            end

            # Only the axes of the entries can be zoomed or panned. The axes of the annotations (`xaxis`, `yaxis`) and
            # of the dendograms (`xaxis3`, `yaxis3`) only lay them out.
            nested_test("fixed") do
                layout = JSON.parse(graph.json)["layout"]
                fixed_axes = sort!([
                    key for (key, axis) in layout if
                    occursin(r"^[xy]axis[0-9]*$", key) && get(axis, "fixedrange", false) === true
                ])
                @test fixed_axes == ["xaxis", "xaxis3", "yaxis", "yaxis3"]
                return nothing
            end

            nested_test("gaps") do
                graph.data.rows.arrangement.groups.vector = [1, 2, 2]
                graph.data.columns.arrangement.groups.vector = [1, 1, 2, 3]
                graph.data.rows.entities.names = ["X", "Y", "Z"]
                graph.data.columns.entities.names = ["A", "B", "C", "D"]
                test_html(graph, "heatmap.annotations.dendogram.gaps.html")
                return nothing
            end

            # The browser script moves a figure laid out at one size to where the layout at another size puts things:
            # the positions, the boundaries, the dendogram lines, the ticks, the ranges, the gap shapes, and the domains
            # of the heatmap, its annotations and its dendograms.
            nested_test("pixels") do
                graph.data.rows.arrangement.groups.vector = [1, 2, 2]
                graph.data.columns.arrangement.groups.vector = [1, 1, 2, 3]
                graph.data.rows.entities.names = ["X", "Y", "Z"]
                graph.data.columns.entities.names = ["A", "B", "C", "D"]
                @test pixels_mismatches(graph; from_size = PixelSize(700, 450), to_size = PixelSize(1300, 900))[1] == []
                @test pixels_mismatches(graph; from_size = PixelSize(1300, 900), to_size = PixelSize(500, 700))[1] == []
                meta = JSON.parse(graph.scripted_json)["layout"]["meta"]["some_graphs_pixels"]
                @test sort(collect(keys(meta["scalars"]))) == ["columns", "height", "rows", "width"]
                paths = Set(patch["path"] for patch in meta["patches"])
                @test "x" in paths && "y" in paths
                for (prefix, suffix) in
                    (("", ".range"), ("", ".tickvals"), ("", ".domain"), ("shapes[", ".x0"), ("shapes[", ".y1"))
                    @test any(startswith(path, prefix) && endswith(path, suffix) for path in paths)
                end
                @test !occursin("some_graphs_pixels", graph.json)
                return nothing
            end

            # The browser script keeps a range the user zoomed into, also when the plot is resized, and patches the
            # range again once a double click resets it to the range the figure was built with.
            nested_test("zoom") do
                graph.data.rows.arrangement.groups.vector = [1, 2, 2]
                graph.data.columns.arrangement.groups.vector = [1, 1, 2, 3]
                graph.data.rows.entities.names = ["X", "Y", "Z"]
                graph.data.columns.entities.names = ["A", "B", "C", "D"]
                figure_json = graph_to_json(graph; kind = ScriptedFigure)
                program = """
                    $(SOME_GRAPHS_SCRIPT)
                    const figure = $(figure_json);
                    const built_layout = JSON.parse(JSON.stringify(figure.layout));
                    const handlers = [];
                    const double_click_handlers = [];
                    const graph = {
                      data: figure.data,
                      layout: figure.layout,
                      on: (event, handler) =>
                        (event === "plotly_doubleclick" ? double_click_handlers : handlers).push(handler),
                      _fullLayout: { _size: { w: 1100, h: 700 } },
                    };
                    const render = () => handlers.forEach((handler) => handler());
                    const set = (object, path, value) => {
                      const parts = path.split(/[.[\\]]/).filter((part) => part !== "");
                      const last = parts.pop();
                      parts.reduce((each, part) => each[part], object)[last] = value;
                    };
                    let n_changes = 0;
                    const plotly = {
                      relayout: (graph, update) => {
                        n_changes += 1;
                        for (const [path, value] of Object.entries(update)) {
                          if (path !== "_doNotReportToPy") {
                            set(graph.layout, path, value);
                          }
                        }
                        if (n_changes < 100) {
                          render();
                        }
                      },
                      update: (graph, data_update, layout_update, traces) => {
                        n_changes += 1;
                        for (const [path, value] of Object.entries(layout_update)) {
                          if (path !== "_doNotReportToPy") {
                            set(graph.layout, path, value);
                          }
                        }
                        for (const [path, values] of Object.entries(data_update)) {
                          if (path !== "_doNotReportToPy") {
                            traces.forEach((trace, index) => {
                              graph.data[trace][path] = values[index];
                            });
                          }
                        }
                        if (n_changes < 100) {
                          render();
                        }
                      },
                      restyle: () => {},
                    };
                    some_graphs_attach(graph, plotly);
                    const axis = graph.layout.meta.some_graphs_pixels.patches
                      .map((patch) => patch.path)
                      .find((path) => /^[xy]axis[0-9]*[.]range\$/.test(path))
                      .split(".")[0];
                    const range = () => graph.layout[axis].range.slice();
                    const drawn = range();
                    // Like Plotly's zoom, which writes into the range's array.
                    graph.layout[axis].range[0] = drawn[0] + 0.5;
                    graph.layout[axis].range[1] = drawn[0] + 1.5;
                    render();
                    const zoomed = range();
                    graph._fullLayout._size = { w: 1400, h: 900 };
                    render();
                    const resized = range();
                    // Like Plotly's double click, which resets the range to the one it first drew.
                    double_click_handlers.forEach((handler) => handler());
                    graph.layout[axis].range = built_layout[axis].range.slice();
                    render();
                    const reset = range();
                    console.log(JSON.stringify({ built: built_layout[axis].range, drawn, zoomed, resized, reset }));
                    """
                ranges = JSON.parse(read(`$(NodeJS_22_jll.node()) -e $(program)`, String))
                @test ranges["drawn"][2] != ranges["built"][2]
                @test ranges["zoomed"] == ranges["drawn"][1] .+ [0.5, 1.5]
                @test ranges["resized"] == ranges["zoomed"]
                @test ranges["reset"][2] != ranges["built"][2]
                @test ranges["reset"][2] != ranges["drawn"][2]
                return nothing
            end
        end

        nested_test("gaps") do
            graph.data.rows.arrangement.groups.vector = [1, 2, 2]
            graph.data.columns.arrangement.groups.vector = [1, 1, 2, 3]
            graph.data.rows.entities.names = ["X", "Y", "Z"]
            graph.data.columns.entities.names = ["A", "B", "C", "D"]
            test_html(graph, "heatmap.annotations.gaps.html")
            return nothing
        end

        nested_test("legend") do
            graph.data.entries.title = "values"
            graph.configuration.entries.colors.legend.show = true
            graph.data.rows.annotations[1].colors.legend.show = true
            graph.data.columns.annotations[1].colors.legend.show = true
            graph.data.rows.entities.names = ["X", "Y", "Z"]
            graph.data.columns.entities.names = ["A", "B", "C", "D"]
            test_html(graph, "heatmap.annotations.legend.html")
            return nothing
        end

        nested_test("reorder") do
            nested_test("rows") do
                graph.data.rows.entities.order = [1, 3, 2]
                test_html(graph, "heatmap.reorder.rows.html")
                return nothing
            end

            nested_test("columns") do
                graph.data.columns.entities.order = [1, 3, 2, 4]
                test_html(graph, "heatmap.reorder.columns.html")
                return nothing
            end

            nested_test("both") do
                graph.data.rows.entities.order = [1, 3, 2]
                graph.data.columns.entities.order = [1, 3, 2, 4]
                test_html(graph, "heatmap.reorder.both.html")
                return nothing
            end

            nested_test("order_by") do
                nested_test("()") do
                    # Entries of equal values keep their order, so this is the order `[1, 3, 2, 4]`.
                    graph.data.columns.arrangement.order_by.vector = [1, 3, 2, 3]
                    test_html(graph, "heatmap.reorder.order_by.html")
                    return nothing
                end

                nested_test("groups") do
                    graph.data.columns.arrangement.groups.vector = ["A", "A", "B", "B"]
                    graph.configuration.columns.tree_source = ClusteredTree
                    # This order interleaves the groups, and the clustering keeps each group contiguous anyway.
                    put_vector_data!(columns_order_by_vector_data_fields(graph), [1, 3, 2, 4])
                    groups = graph.data.columns.arrangement.groups.vector[graph_placement(graph).columns.order]
                    @test groups in (["A", "A", "B", "B"], ["B", "B", "A", "A"])
                    test_html(graph, "heatmap.reorder.order_by.groups.html")
                    return nothing
                end
            end

            nested_test("dendogram") do
                graph.data.rows.entities.order = [1, 3, 2]
                graph.data.columns.entities.order = [1, 3, 2, 4]
                graph.configuration.rows.dendogram_size = 80
                graph.configuration.columns.dendogram_size = 80
                graph.configuration.columns.tree_source = ClusteredTree
                return test_html(graph, "heatmap.reorder.dendogram.html")
            end

            nested_test("ward") do
                graph.data.entries.matrix = graph.data.entries.matrix[[1, 3, 2], [1, 3, 2, 4]]
                graph.configuration.rows.order_source = GruvaeusWainerTreeReorder
                graph.configuration.columns.order_source = GruvaeusWainerTreeReorder
                test_html(graph, "heatmap.reorder.ward.html")
                return nothing
            end

            nested_test("slant") do
                nested_test("rows") do
                    graph.configuration.rows.order_source = SlantedOrder

                    nested_test("()") do
                        test_html(graph, "heatmap.reorder.slanted.rows.html")
                        return nothing
                    end

                    nested_test("same") do
                        graph.data.entries.matrix = [
                            0 1 2;
                            7 6 5;
                            8 9 10;
                        ]
                        pop!(graph.data.columns.annotations[1].values.vector)
                        graph.configuration.columns.order_source = SameOrder
                        return test_html(graph, "heatmap.reorder.slanted.rows.same.html")
                    end
                end

                nested_test("columns") do
                    graph.configuration.columns.order_source = SlantedOrder

                    nested_test("()") do
                        test_html(graph, "heatmap.reorder.slanted.columns.html")
                        return nothing
                    end

                    nested_test("same") do
                        graph.data.entries.matrix = [
                            0 1 2;
                            7 6 5;
                            8 9 10;
                        ]
                        pop!(graph.data.columns.annotations[1].values.vector)
                        graph.configuration.rows.order_source = SameOrder
                        return test_html(graph, "heatmap.reorder.slanted.columns.same.html")
                    end
                end

                nested_test("both") do
                    graph.configuration.rows.order_source = SlantedOrder
                    graph.configuration.columns.order_source = SlantedOrder
                    test_html(graph, "heatmap.reorder.slanted.both.html")
                    return nothing
                end

                nested_test("hclust") do
                    graph.configuration.rows.tree_source = ClusteredTree
                    graph.configuration.rows.order_source = SlantedOrder
                    graph.configuration.columns.tree_source = ClusteredTree
                    graph.configuration.columns.order_source = SlantedOrder
                    test_html(graph, "heatmap.reorder.slanted.hclust.html")
                    return nothing
                end

                # A side which slants the entries on its own slants them against the final order of the other side.
                nested_test("follow") do
                    nested_test("()") do
                        graph = heatmap_graph(; entries = MatrixValuesData(; matrix = [0 1; 1 0]))
                        graph.data.columns.entities.order = [2, 1]
                        graph.configuration.rows.order_source = SlantedOrder
                        @test graph_placement(graph).rows.order == [1, 2]
                        return nothing
                    end

                    # The other side copies the structure of the tree of the slanted side, before it is ordered by the
                    # slant.
                    nested_test("same_tree") do
                        matrix = [
                            0 1 2;
                            7 6 5;
                            8 9 10;
                        ]

                        nested_test("rows") do
                            graph = heatmap_graph(; entries = MatrixValuesData(; matrix = matrix))
                            graph.data.columns.entities.order = [3, 2, 1]
                            graph.configuration.rows.order_source = SlantedOrder
                            graph.configuration.columns.tree_source = SameTree

                            nested_test("clustered") do
                                graph.configuration.rows.tree_source = ClusteredTree
                                @test graph_placement(graph).columns.order == [3, 2, 1]
                                @test graph_placement(graph).rows.order == [1, 3, 2]
                                return nothing
                            end

                            nested_test("given") do
                                graph.data.rows.arrangement.hclust = hclust(pairwise(Euclidean(), matrix; dims = 1))
                                @test graph_placement(graph).columns.order == [3, 2, 1]
                                @test graph_placement(graph).rows.order == [1, 3, 2]
                                return nothing
                            end
                        end

                        nested_test("columns") do
                            graph = heatmap_graph(; entries = MatrixValuesData(; matrix = permutedims(matrix)))
                            graph.data.rows.entities.order = [3, 2, 1]
                            graph.configuration.columns.tree_source = ClusteredTree
                            graph.configuration.columns.order_source = SlantedOrder
                            graph.configuration.rows.tree_source = SameTree
                            @test graph_placement(graph).rows.order == [3, 2, 1]
                            @test graph_placement(graph).columns.order == [1, 3, 2]
                            return nothing
                        end
                    end
                end

                # A side which slants its own `arrange_by` doesn't follow the other side.
                nested_test("arrange_by") do
                    graph = heatmap_graph(; entries = MatrixValuesData(; matrix = [0 1; 1 0]))
                    graph.data.rows.arrangement.arrange_by = [1 0; 0 1]
                    graph.data.columns.arrangement.arrange_by = [1 0; 0 1]
                    graph.configuration.rows.order_source = SlantedOrder
                    graph.configuration.columns.order_source = SlantedOrder
                    @test graph_placement(graph).rows.order == [1, 2]
                    @test graph_placement(graph).columns.order == [1, 2]
                    return nothing
                end
            end
        end
    end

    nested_test("hclust") do
        distances = pairwise(Euclidean(), graph.data.entries.matrix; dims = 2)
        graph.data.columns.arrangement.hclust = hclust(distances)

        nested_test("()") do
            test_html(graph, "heatmap.hclust.html")
            return nothing
        end

        nested_test("dendogram") do
            graph.configuration.rows.order_source = GruvaeusWainerTreeReorder
            graph.configuration.rows.dendogram_size = 80
            graph.configuration.columns.dendogram_size = 80

            nested_test("()") do
                test_html(graph, "heatmap.hclust.dendogram.html")
                return nothing
            end

            nested_test("gaps") do
                graph.data.rows.arrangement.groups.vector = [1, 2, 2]
                graph.data.columns.arrangement.groups.vector = [1, 1, 2, 3]
                graph.data.rows.entities.names = ["X", "Y", "Z"]
                graph.data.columns.entities.names = ["A", "B", "C", "D"]
                test_html(graph, "heatmap.dendogram.gaps.html")
                return nothing
            end
        end

        nested_test("slanted") do
            graph.configuration.columns.order_source = SlantedOrder
            test_html(graph, "heatmap.hclust.slanted.html")
            return nothing
        end
    end

    nested_test("same") do
        graph = heatmap_graph(; entries = MatrixValuesData(; matrix = [
            0 1 2;
            7 6 5;
            8 9 10;
        ]))
        nested_test("rows") do
            graph.configuration.rows.order_source = SameOrder
            graph.data.columns.entities.order = [1, 3, 2]
            test_html(graph, "heatmap.reorder.rows=columns.html")
            return nothing
        end

        nested_test("columns") do
            graph.data.rows.entities.order = [1, 3, 2]
            graph.configuration.columns.order_source = SameOrder
            test_html(graph, "heatmap.reorder.columns=rows.html")
            return nothing
        end

        # The rows copy the columns order, which was clustered without the hidden column; both put it last.
        nested_test("!hidden") do
            graph.data.columns.entities.mask = [true, false, true]
            graph.configuration.columns.order_source = GruvaeusWainerTreeReorder
            graph.configuration.columns.include_hidden = false
            graph.configuration.rows.order_source = SameOrder
            test_html(graph, "heatmap.reorder.rows=columns.!hidden.html")
            @test graph_placement(graph).rows.order == graph_placement(graph).columns.order
            @test graph_placement(graph).columns.order[end] == 2
            return nothing
        end
    end

    nested_test("mask") do
        graph.data.rows.entities.names = ["X", "Y", "Z"]
        graph.data.columns.entities.names = ["A", "B", "C", "D"]
        graph.data.rows.entities.hover_lines = [["R:X", "R:Y", "R:Z"]]
        graph.data.columns.entities.hover_lines = [["C:A", "C:B", "C:C", "C:D"]]
        graph.data.cells.hover_lines = [[
            "XA" "XB" "XC" "XD";
            "YA" "YB" "YC" "YD";
            "ZA" "ZB" "ZC" "ZD";
        ]]
        graph.data.rows.annotations =
            [AnnotationData(; values = VectorValuesData(; vector = [1, 0.5, 0], title = "score"))]
        graph.data.columns.annotations = [
            AnnotationData(;
                values = VectorValuesData(; vector = ["yes", "maybe", "no", "yes"], title = "is"),
                colors = ColorsConfiguration(;
                    palette = Dict("yes" => "black", "maybe" => "darkgray", "no" => "lightgray"),
                ),
            ),
        ]

        nested_test("rows") do
            nested_test("()") do
                graph.data.rows.entities.mask = [true, false, true]
                test_html(graph, "heatmap.mask.rows.html")
                return nothing
            end

            nested_test("!hidden") do
                graph.data.rows.entities.mask = [true, true, false]
                graph.data.rows.annotations[1].colors.scale.include_hidden = false
                test_html(graph, "heatmap.mask.rows.!hidden.html")
                return nothing
            end

            # A cell is hidden when its row is, so the hidden row leaves the range of the colors scale.
            nested_test("!colors") do
                graph.data.rows.entities.mask = [true, true, false]
                @test graph.fig.layout[:coloraxis][:cmax] == 11
                graph.configuration.entries.colors.scale.include_hidden = false
                @test graph.fig.layout[:coloraxis][:cmax] == 7

                # With no mask at all there is nothing to leave out, so the range covers everything again.
                graph.data.rows.entities.mask = nothing
                @test graph.fig.layout[:coloraxis][:cmax] == 11
                return nothing
            end
        end

        nested_test("columns") do
            graph.data.columns.entities.mask = [true, false, true, false]
            test_html(graph, "heatmap.mask.columns.html")
            return nothing
        end

        nested_test("both") do
            graph.data.rows.entities.mask = [true, false, true]
            graph.data.columns.entities.mask = [true, false, true, true]
            graph.data.rows.arrangement.groups.vector = [1, 2, 2]
            graph.data.columns.arrangement.groups.vector = [1, 1, 2, 3]
            test_html(graph, "heatmap.mask.both.html")
            return nothing
        end

        # The order describes all the rows, hidden ones included.
        nested_test("order") do
            graph.data.rows.entities.mask = [true, false, true]
            graph.data.rows.entities.order = [3, 2, 1]
            test_html(graph, "heatmap.mask.order.html")
            @test graph_placement(graph).rows.order == [3, 2, 1]
            return nothing
        end

        # Rows clustered without the hidden row, which comes last; the columns are left alone.
        nested_test("!hidden") do
            graph.data.rows.entities.mask = [true, false, true]
            graph.configuration.rows.include_hidden = false

            nested_test("order") do
                graph.data.rows.entities.order = [3, 2, 1]
                graph.configuration.rows.tree_source = ClusteredTree
                @test graph_placement(graph).rows.order == [3, 1, 2]
                return nothing
            end

            # An order without a tree isn't computed, so hiding some of the rows doesn't move them.
            nested_test("given") do
                graph.data.rows.entities.order = [3, 2, 1]
                @test graph_placement(graph).rows.order == [3, 2, 1]
                return nothing
            end

            nested_test("entry") do
                @test graph_placement(graph).rows.order == [1, 2, 3]
                return nothing
            end

            # A side copying the order of the other one copies all of it.
            nested_test("same") do
                graph = heatmap_graph(; entries = MatrixValuesData(; matrix = [
                    0 1 2;
                    7 6 5;
                    8 9 10;
                ]))

                nested_test("columns") do
                    graph.data.rows.entities.mask = [true, false, true]
                    graph.configuration.rows.include_hidden = false
                    graph.data.rows.entities.order = [3, 2, 1]
                    graph.configuration.columns.order_source = SameOrder
                    @test graph_placement(graph).columns.order == [3, 2, 1]
                    return nothing
                end

                nested_test("rows") do
                    graph.data.columns.entities.mask = [true, false, true]
                    graph.configuration.columns.include_hidden = false
                    graph.data.columns.entities.order = [3, 2, 1]
                    graph.configuration.rows.order_source = SameOrder
                    @test graph_placement(graph).rows.order == [3, 2, 1]
                    return nothing
                end

                # A side copying the order and the tree copies all of both.
                nested_test("tree") do
                    graph.data.columns.entities.mask = [true, false, true]
                    graph.configuration.columns.include_hidden = false
                    graph.configuration.columns.tree_source = ClusteredTree
                    graph.configuration.rows.order_source = SameOrder
                    graph.configuration.rows.dendogram_size = 40
                    @test graph_placement(graph).rows.order == graph_placement(graph).columns.order
                    @test graph_placement(graph).rows.hclust.merges == graph_placement(graph).columns.hclust.merges
                    return nothing
                end

                # A side copying the order by its own given tree reorders all of that tree by it.
                nested_test("hclust") do
                    nested_test("columns") do
                        graph.data.rows.entities.mask = [true, false, true]
                        graph.configuration.rows.include_hidden = false
                        graph.data.rows.entities.order = [3, 2, 1]
                        graph.data.columns.arrangement.hclust =
                            hclust(pairwise(Euclidean(), graph.data.entries.matrix; dims = 2))
                        graph.configuration.columns.order_source = SameOrder
                        @test graph_placement(graph).columns.order == [3, 2, 1]
                        @test graph_placement(graph).columns.hclust.order == [3, 2, 1]
                        return nothing
                    end

                    nested_test("rows") do
                        graph.data.columns.entities.mask = [true, false, true]
                        graph.configuration.columns.include_hidden = false
                        graph.data.columns.entities.order = [3, 2, 1]
                        graph.data.rows.arrangement.hclust =
                            hclust(pairwise(Euclidean(), graph.data.entries.matrix; dims = 1))
                        graph.configuration.rows.order_source = SameOrder
                        @test graph_placement(graph).rows.order == [3, 2, 1]
                        @test graph_placement(graph).rows.hclust.order == [3, 2, 1]
                        return nothing
                    end
                end
            end

            nested_test("arrange_by") do
                graph.data.rows.arrangement.arrange_by = Float32[1 2; 3 4; 5 6]
                graph.configuration.rows.order_source = GruvaeusWainerTreeReorder
                @test sort(graph_placement(graph).rows.order) == 1:3
                @test graph_placement(graph).rows.order[end] == 2
                @test graph_placement(graph).columns.order == 1:4
                return nothing
            end
        end

        # The clustering sees all the columns, hidden ones included; only the drawn tree is pruned.
        nested_test("dendogram") do
            graph.configuration.columns.order_source = GruvaeusWainerTreeReorder
            graph.configuration.columns.dendogram_size = 80

            nested_test("()") do
                graph.data.columns.entities.mask = [true, false, true, true]
                test_html(graph, "heatmap.mask.dendogram.html")
                @test sort(graph_placement(graph).columns.order) == 1:4
                @test graph_placement(graph).columns.hclust.order == graph_placement(graph).columns.order

                other_graph = heatmap_graph(; entries = MatrixValuesData(; matrix = graph.data.entries.matrix))
                other_graph.data.columns.arrangement.hclust = graph_placement(graph).columns.hclust
                @test graph_placement(other_graph).columns.order == graph_placement(graph).columns.order
                return nothing
            end

            nested_test("first") do
                graph.data.columns.entities.mask = [false, true, true, true]
                test_html(graph, "heatmap.mask.dendogram.first.html")
                return nothing
            end

            # The clustering sees only the shown columns; the order and the tree still cover all of them, hidden last.
            nested_test("!hidden") do
                graph.data.columns.entities.mask = [true, false, true, true]
                graph.configuration.columns.include_hidden = false
                test_html(graph, "heatmap.mask.dendogram.!hidden.html")
                @test sort(graph_placement(graph).columns.order) == 1:4
                @test graph_placement(graph).columns.order[end] == 2
                @test graph_placement(graph).columns.hclust.order == graph_placement(graph).columns.order

                other_graph = heatmap_graph(; entries = MatrixValuesData(; matrix = graph.data.entries.matrix))
                other_graph.data.columns.entities.mask = graph.data.columns.entities.mask
                other_graph.data.columns.arrangement.hclust = graph_placement(graph).columns.hclust
                @test graph_placement(other_graph).columns.order == graph_placement(graph).columns.order
                return nothing
            end
        end
    end

    nested_test("hovers") do
        graph.data.rows.entities.names = ["X", "Y", "Z"]
        graph.data.columns.entities.names = ["A", "B", "C", "D"]

        nested_test("entries") do
            graph.data.cells.hover_lines = [[
                "XA" "XB" "XC" "XD";
                "YA" "YB" "YC" "YD";
                "ZA" "ZB" "ZC" "ZD";
            ]]

            nested_test("()") do
                test_html(graph, "heatmap.hovers.entries.html")
                return nothing
            end

            nested_test("gaps") do
                graph.data.rows.arrangement.groups.vector = [1, 2, 2]
                graph.data.columns.arrangement.groups.vector = [1, 1, 2, 3]
                graph.data.rows.entities.names = ["X", "Y", "Z"]
                graph.data.columns.entities.names = ["A", "B", "C", "D"]
                test_html(graph, "heatmap.hovers.entries.gaps.html")
                return nothing
            end
        end

        nested_test("axes") do
            graph.data.rows.entities.hover_lines = [["R:X", "R:Y", "R:Z"]]
            graph.data.columns.entities.hover_lines = [["C:A", "C:B", "C:C", "C:D"]]

            nested_test("()") do
                test_html(graph, "heatmap.hovers.axes.html")
                return nothing
            end

            nested_test("gaps") do
                graph.data.rows.arrangement.groups.vector = [1, 2, 2]
                graph.data.columns.arrangement.groups.vector = [1, 1, 2, 3]
                graph.data.rows.entities.names = ["X", "Y", "Z"]
                graph.data.columns.entities.names = ["A", "B", "C", "D"]
                test_html(graph, "heatmap.hovers.axes.gaps.html")
                return nothing
            end
        end

        nested_test("both") do
            graph.data.cells.hover_lines = [[
                "XA" "XB" "XC" "XD";
                "YA" "YB" "YC" "YD";
                "ZA" "ZB" "ZC" "ZD";
            ]]
            graph.data.rows.entities.hover_lines = [["R:X", "R:Y", "R:Z"]]
            graph.data.columns.entities.hover_lines = [["C:A", "C:B", "C:C", "C:D"]]

            nested_test("()") do
                test_html(graph, "heatmap.hovers.both.html")
                return nothing
            end

            nested_test("gaps") do
                graph.data.rows.arrangement.groups.vector = [1, 2, 2]
                graph.data.columns.arrangement.groups.vector = [1, 1, 2, 3]
                graph.data.rows.entities.names = ["X", "Y", "Z"]
                graph.data.columns.entities.names = ["A", "B", "C", "D"]
                test_html(graph, "heatmap.hovers.both.gaps.html")
                return nothing
            end
        end

        # The hovers which the browser script builds for a scripted figure are the full figure's, on every scale: from
        # the colors values (recovered from `z`), another matrix of values, finished texts, and the rows and columns.
        nested_test("scripted") do
            graph.data.rows.entities.hover_lines = [["R:X", "R:Y", "R:Z"]]
            graph.data.columns.entities.hover_lines = [["C:A", "C:B", "C:C", "C:D"]]
            graph.data.rows.arrangement.groups.vector = [1, 2, 2]
            graph.data.columns.arrangement.groups.vector = [1, 1, 2, 3]
            values = Float32[0.25 0.5 1 2; 4 8 16 32; 0.125 64 128 256]
            for (log_base, percent, hover_format, fallback_template) in (
                (nothing, false, nothing, "V: %{z:.3g}<extra></extra>"),
                (nothing, true, nothing, "V: %{z:.3g}%<extra></extra>"),
                (Log2Base, false, nothing, "V: <sub>2</sub>%{z:.2f}<extra></extra>"),
                (Log10Base, false, nothing, "V: <sub>10</sub>%{z:.2f}<extra></extra>"),
                (nothing, true, percent_format(; digits = 1), "V: %{z:.1f}%<extra></extra>"),
                (
                    Log2Base,
                    false,
                    log_hover_format(number_format(; sigdigits = 3); log_base = Log2Base),
                    "V: <sub>2</sub>%{z:.2f}<extra></extra>",
                ),
                (
                    Log10Base,
                    true,
                    log_hover_format(percent_format(; sigdigits = 3); log_base = Log10Base, percent = true),
                    "V: <sub>10</sub>%{z:.2f}<extra></extra>",
                ),
            )
                graph.configuration.entries.colors.scale.log_base = log_base
                graph.configuration.entries.colors.scale.percent = percent
                graph.data.cells.hover_lines = MatrixHoverLine[]
                put_matrix_data!(entries_matrix_fields(graph), values; title = "V", hover_format)
                push!(graph.data.cells.hover_lines, MatrixHoverValues(; values = values .* 2, title = "W"))
                push!(graph.data.cells.hover_lines, ["XA" "XB" "XC" "XD"; "YA" "YB" "YC" "YD"; "ZA" "ZB" "ZC" "ZD"])
                @test scripted_hovers_texts(graph) == full_hovers_texts(graph)
                trace = only(
                    trace for trace in graph_to_figure(graph; kind = ScriptedFigure).data if haskey(trace.fields, :z)
                )
                @test trace.fields[:hovertemplate] == fallback_template
            end

            # Values which aren't floating point are shown as Julia prints them, also without the column hovers.
            graph.configuration.entries.colors.scale.log_base = nothing
            graph.configuration.entries.colors.scale.percent = false
            graph.data.cells.hover_lines = MatrixHoverLine[]
            graph.data.columns.entities.names = nothing
            graph.data.columns.entities.hover_lines = VectorHoverLine[]
            counts = [1 2 3 4; 5 6 7 8; 9 10 11 12]
            put_matrix_data!(entries_matrix_fields(graph), counts; title = "N")
            push!(graph.data.cells.hover_lines, MatrixHoverValues(; values = counts .* 2))
            @test scripted_hovers_texts(graph) == full_hovers_texts(graph)
            trace =
                only(trace for trace in graph_to_figure(graph; kind = ScriptedFigure).data if haskey(trace.fields, :z))
            @test trace.fields[:hovertemplate] == "N: %{z}<extra></extra>"
            @test occursin("some_graphs_hovers", graph.scripted_json)
            @test !occursin("some_graphs_hovers", graph.json)

            # A static figure has neither the text of the cells nor what the script needs to build it.
            trace =
                only(trace for trace in graph_to_figure(graph; kind = StaticFigure).data if haskey(trace.fields, :z))
            @test get(trace.fields, :text, nothing) === nothing
            @test !haskey(trace.fields, :meta)
            @test trace.fields[:hoverinfo] == "none"
            return nothing
        end
    end

    # A matrix is sent as a binary array, of the type of its values, or of the narrowest type which holds them.
    nested_test("binary") do
        for (matrix, dtype) in (
            (Float32[1 2; 3 4], "f4"),
            (Union{Float32, Missing}[1 missing; 3 4], "f4"),
            ([1.0 2.0; 3.0 4.0], "f8"),
            (Int64[1 2; 3 4], "i4"),
            (UInt64[1 2; 3 4], "u4"),
            (Int64[1 2; 3 typemax(Int64)], "f8"),
            (Int16[1 2; 3 4], "i2"),
            (Bool[true false; false true], "u1"),
            (Rational{Int}[1//2 1; 3 4], "f8"),
        )
            binary = SomeGraphs.Heatmaps.binary_matrix(matrix)
            @test binary["dtype"] == dtype
            @test binary["shape"] == "2,2"
            if dtype != "f8" || eltype(matrix) == Float64
                columns = JSON.parse(decoded_binary_array(JSON.json(binary)))
                @test columns == [
                    [Float64(matrix[1, 1]), Float64(matrix[2, 1])],
                    [matrix[1, 2] === missing ? nothing : Float64(matrix[1, 2]), Float64(matrix[2, 2])],
                ]
            end
        end
        return nothing
    end

    nested_test("placement") do
        nested_test("()") do
            @test graph_placement(graph).rows.order == 1:3
            @test graph_placement(graph).columns.order == 1:4
            @test graph_placement(graph).rows.hclust === nothing
            @test graph_placement(graph).columns.hclust === nothing
            return nothing
        end

        nested_test("only") do
            @test cached_placement(graph) === nothing
            graph.fig
            placement = cached_placement(graph)
            @test placement !== nothing
            @test graph_placement(graph) === placement
            graph.fig
            @test graph_placement(graph) === placement
            return nothing
        end

        # The sources inferred from what is given, by what they yield. Columns 1 and 3 are close, as are 2 and 4, so a
        # clustering pairs them, and the Gruvaeus and Wainer order of the pairs puts the close 2 and 3 side by side.
        nested_test("sources") do
            graph.data.entries.matrix = Float32[0 5 1 6; 0 5 1 6; 0 5 1 6]
            distances = pairwise(Euclidean(), graph.data.entries.matrix; dims = 2)
            tree = hclust(distances)

            nested_test("dendogram") do
                graph.configuration.columns.dendogram_size = 40
                @test graph_placement(graph).columns.order in ([1, 3, 2, 4], [4, 2, 3, 1])
                @test graph_placement(graph).columns.hclust.order == graph_placement(graph).columns.order
                return nothing
            end

            nested_test("order+dendogram") do
                graph.data.columns.entities.order = [2, 1, 4, 3]
                graph.configuration.columns.dendogram_size = 40
                @test graph_placement(graph).columns.order == [2, 1, 4, 3]
                @test graph_placement(graph).columns.hclust.order == [2, 1, 4, 3]
                return nothing
            end

            nested_test("hclust") do
                graph.data.columns.arrangement.hclust = tree
                @test graph_placement(graph).columns.order == tree.order
                @test graph_placement(graph).columns.hclust === tree
                return nothing
            end

            # Reversing the order of the tree swaps the two subtrees of every merge.
            nested_test("hclust+order") do
                graph.data.columns.arrangement.hclust = tree
                graph.data.columns.entities.order = reverse(tree.order)
                @test graph_placement(graph).columns.order == reverse(tree.order)
                @test graph_placement(graph).columns.hclust.order == reverse(tree.order)
                @test graph_placement(graph).columns.hclust.merges == tree.merges[:, [2, 1]]
                return nothing
            end

            nested_test("clustered+order") do
                graph.data.columns.entities.order = [4, 3, 2, 1]
                graph.configuration.columns.tree_source = ClusteredTree
                graph.configuration.columns.dendogram_size = 40
                @test graph_placement(graph).columns.order == [4, 2, 3, 1]
                @test graph_placement(graph).columns.hclust.order == [4, 2, 3, 1]
                return nothing
            end

            nested_test("slanted+dendogram") do
                graph.configuration.columns.order_source = SlantedOrder
                graph.configuration.columns.dendogram_size = 40
                @test graph_placement(graph).columns.hclust.order == graph_placement(graph).columns.order
                return nothing
            end

            nested_test("same") do
                graph.data.entries.matrix = Float32[0 5 1; 0 5 1; 0 5 1]
                graph.configuration.rows.order_source = SameOrder
                graph.configuration.rows.dendogram_size = 40
                graph.configuration.columns.dendogram_size = 40

                nested_test("tree") do
                    @test graph_placement(graph).rows.order == graph_placement(graph).columns.order
                    @test graph_placement(graph).rows.hclust.merges == graph_placement(graph).columns.hclust.merges
                    @test graph_placement(graph).rows.hclust.order == graph_placement(graph).columns.hclust.order
                    return nothing
                end

                nested_test("order") do
                    graph.configuration.rows.tree_source = OrderTree
                    @test graph_placement(graph).rows.order == graph_placement(graph).columns.order
                    @test graph_placement(graph).rows.hclust !== graph_placement(graph).columns.hclust
                    @test graph_placement(graph).rows.hclust.order == graph_placement(graph).rows.order
                    return nothing
                end
            end
        end

        # The groups constrain the clustering, so they change the order - but only once the cache is reset.
        nested_test("reset") do
            graph.configuration.columns.order_source = GruvaeusWainerTreeReorder
            graph.data.columns.arrangement.groups.vector = [1, 1, 2, 2]
            grouped_order = graph_placement(graph).columns.order

            graph.data.columns.arrangement.groups.vector = [1, 2, 2, 1]
            @test graph_placement(graph).columns.order == grouped_order

            reset_placement!(graph)
            @test cached_placement(graph) === nothing
            @test graph_placement(graph).columns.order != grouped_order
            return nothing
        end

        nested_test("reorder") do
            graph.configuration.columns.order_source = GruvaeusWainerTreeReorder
            @test sort(graph_placement(graph).columns.order) == 1:4
            @test graph_placement(graph).columns.hclust !== nothing

            nested_test("vector") do
                other_graph = heatmap_graph(; entries = MatrixValuesData(; matrix = graph.data.entries.matrix))
                other_graph.data.columns.entities.order = graph_placement(graph).columns.order
                @test graph_placement(other_graph).columns.order == graph_placement(graph).columns.order
                # The same figure of other data, so only the revision of the view differs.
                @test replace(other_graph.json, UI_REVISION_REGEX => "") == replace(graph.json, UI_REVISION_REGEX => "")
                return nothing
            end

            nested_test("hclust") do
                other_graph =
                    heatmap_graph(; entries = MatrixValuesData(; matrix = reverse(graph.data.entries.matrix; dims = 1)))
                other_graph.data.columns.arrangement.hclust = graph_placement(graph).columns.hclust
                @test graph_placement(other_graph).columns.order == graph_placement(graph).columns.order
                return nothing
            end

            # The order is that of the data, so it is unaffected by which corner the origin is displayed at, and can be
            # fed back into a graph with the same origin without being flipped a second time.
            nested_test("origin") do
                columns_order = graph_placement(graph).columns.order
                graph.configuration.origin = HeatmapTopLeft
                reset_placement!(graph)
                @test graph_placement(graph).columns.order == columns_order
                @test graph_placement(graph).rows.order == 1:3

                other_graph = heatmap_graph(; entries = MatrixValuesData(; matrix = graph.data.entries.matrix))
                other_graph.data.columns.entities.order = columns_order
                other_graph.configuration.origin = HeatmapTopLeft
                # The same figure of other data, so only the revision of the view differs.
                @test replace(other_graph.json, UI_REVISION_REGEX => "") == replace(graph.json, UI_REVISION_REGEX => "")
                return nothing
            end
        end

        # Two entries the metric can't compare (flat) are at a distance of 0. A flat entry is at a distance of 1 from
        # any other entry.
        nested_test("flat") do
            side_configuration = HeatmapSideConfiguration()

            nested_test("constant") do
                side_configuration.metric = CorrelationMetric
                distances, _ = SomeGraphs.Heatmaps.side_distances(
                    some_graphs_value(side_configuration),
                    Float32[0 5 1 7; 1 5 2 7; 2 5 0 7],
                )
                @test distances[2, 4] == distances[4, 2] == 0
                @test distances[1, 2] == distances[2, 3] == distances[3, 4] == 1
                return nothing
            end

            nested_test("zero") do
                side_configuration.metric = CosineMetric
                distances, _ = SomeGraphs.Heatmaps.side_distances(
                    some_graphs_value(side_configuration),
                    Float32[0 0 1 0; 1 0 2 0; 2 0 0 0],
                )
                @test distances[2, 4] == distances[4, 2] == 0
                @test distances[1, 2] == distances[2, 3] == distances[3, 4] == 1
                return nothing
            end

            # The flat columns are clustered together.
            nested_test("placement") do
                graph.data.entries.matrix = Float32[0 5 1 7; 1 5 2 7; 2 5 0 7]
                graph.configuration.columns.tree_source = ClusteredTree
                graph.configuration.columns.metric = CorrelationMetric
                order = graph_placement(graph).columns.order
                @test abs(findfirst(==(2), order) - findfirst(==(4), order)) == 1
                @test all(isfinite, graph_placement(graph).columns.hclust.heights)
                return nothing
            end
        end

        # The matrix is clustered as its colors show it. By the values, column 2 is nearer to column 1 than to column 3.
        # By their logs, it is nearer to column 3.
        nested_test("log") do
            graph.data.entries.matrix = Float32[1 4 9; 1 4 9; 1 4 9]
            graph.configuration.columns.tree_source = ClusteredTree

            nested_test("linear") do
                @test Set(graph_placement(graph).columns.hclust.merges[1, :]) == Set([-1, -2])
                return nothing
            end

            nested_test("log2") do
                graph.configuration.entries.colors.scale.log_base = Log2Base
                @test Set(graph_placement(graph).columns.hclust.merges[1, :]) == Set([-2, -3])
                return nothing
            end

            nested_test("arrange_by") do
                graph.configuration.entries.colors.scale.log_base = Log2Base
                graph.data.columns.arrangement.arrange_by = graph.data.entries.matrix
                @test Set(graph_placement(graph).columns.hclust.merges[1, :]) == Set([-1, -2])
                return nothing
            end
        end

        # Whether the placement of each side of the graph can be reused for a changed graph, by what the side reads (see
        # the table in `HeatmapSideConfiguration`). Data is compared by identity, so both graphs share their data.
        nested_test("reuse") do
            new_graph = heatmap_graph(; entries = MatrixValuesData(; matrix = graph.data.entries.matrix))

            nested_test("()") do
                @test reusable_sides(graph, new_graph) == (true, true)
                return nothing
            end

            nested_test("look") do
                new_graph.configuration.columns.ticks_angle = 45
                new_graph.configuration.columns.groups_gap = 10
                @test reusable_sides(graph, new_graph) == (true, true)
                return nothing
            end

            nested_test("n_entries") do
                new_graph.data.entries.matrix = hcat(graph.data.entries.matrix, [4, 3, 12])
                @test reusable_sides(graph, new_graph) == (true, false)
                return nothing
            end

            # A dendogram needs a tree, but its size doesn't change it.
            nested_test("dendogram") do
                nested_test("shown") do
                    new_graph.configuration.columns.dendogram_size = 40
                    @test reusable_sides(graph, new_graph) == (true, false)
                    return nothing
                end

                nested_test("size") do
                    graph.configuration.columns.dendogram_size = 40
                    new_graph.configuration.columns.dendogram_size = 60
                    @test reusable_sides(graph, new_graph) == (true, true)
                    return nothing
                end
            end

            # An equal copy of the data counts as a change.
            nested_test("order") do
                order = Int32[4, 3, 2, 1]
                graph.data.columns.entities.order = order

                nested_test("same") do
                    new_graph.data.columns.entities.order = order
                    @test reusable_sides(graph, new_graph) == (true, true)
                    return nothing
                end

                nested_test("copy") do
                    new_graph.data.columns.entities.order = copy(order)
                    @test reusable_sides(graph, new_graph) == (true, false)
                    return nothing
                end
            end

            nested_test("order_by") do
                graph.data.columns.arrangement.order_by.vector = [4, 3, 2, 1]
                new_graph.data.columns.arrangement.order_by.vector = [1, 2, 3, 4]
                @test reusable_sides(graph, new_graph) == (true, false)
                return nothing
            end

            nested_test("hclust") do
                distances = pairwise(Euclidean(), graph.data.entries.matrix; dims = 2)
                graph.data.columns.arrangement.hclust = hclust(distances)
                new_graph.data.columns.arrangement.hclust = hclust(distances; linkage = :average)
                @test reusable_sides(graph, new_graph) == (true, false)
                return nothing
            end

            nested_test("clustered") do
                graph.configuration.columns.tree_source = ClusteredTree
                new_graph.configuration.columns.tree_source = ClusteredTree

                nested_test("linkage") do
                    new_graph.configuration.columns.linkage = AverageLinkage
                    @test reusable_sides(graph, new_graph) == (true, false)
                    return nothing
                end

                nested_test("metric") do
                    new_graph.configuration.columns.metric = ManhattanMetric
                    @test reusable_sides(graph, new_graph) == (true, false)
                    return nothing
                end

                nested_test("groups") do
                    groups = [1, 1, 2, 2]
                    graph.data.columns.arrangement.groups.vector = groups
                    new_graph.data.columns.arrangement.groups.vector = [1, 2, 2, 1]
                    @test reusable_sides(graph, new_graph) == (true, false)
                    return nothing
                end

                nested_test("matrix") do
                    new_graph.data.entries.matrix = reverse(graph.data.entries.matrix; dims = 2)
                    @test reusable_sides(graph, new_graph) == (true, false)
                    return nothing
                end

                # The matrix is read as its colors show it.
                nested_test("log") do
                    graph.configuration.entries.colors.scale.log_regularization = 1
                    new_graph.configuration.entries.colors.scale.log_regularization = 1

                    nested_test("base") do
                        graph.configuration.entries.colors.scale.log_base = Log10Base
                        new_graph.configuration.entries.colors.scale.log_base = Log2Base
                        @test reusable_sides(graph, new_graph) == (true, false)
                        return nothing
                    end

                    nested_test("regularization") do
                        graph.configuration.entries.colors.scale.log_base = Log2Base
                        new_graph.configuration.entries.colors.scale.log_base = Log2Base
                        new_graph.configuration.entries.colors.scale.log_regularization = 2
                        @test reusable_sides(graph, new_graph) == (true, false)
                        return nothing
                    end
                end

                nested_test("arrange_by") do
                    arrange_by = Float32[0 5 1 6; 1 6 0 5]
                    graph.data.columns.arrangement.arrange_by = arrange_by
                    new_graph.data.columns.arrangement.arrange_by = arrange_by
                    new_graph.data.entries.matrix = reverse(graph.data.entries.matrix; dims = 2)
                    @test reusable_sides(graph, new_graph) == (true, true)
                    return nothing
                end

                nested_test("mask") do
                    graph.data.columns.entities.mask = [true, true, false, true]
                    new_graph.data.columns.entities.mask = [true, false, true, true]

                    nested_test("shown") do
                        @test reusable_sides(graph, new_graph) == (true, true)
                        return nothing
                    end

                    nested_test("cut") do
                        graph.configuration.columns.include_hidden = false
                        new_graph.configuration.columns.include_hidden = false
                        @test reusable_sides(graph, new_graph) == (true, false)
                        return nothing
                    end

                    # The rows read the matrix without the hidden columns.
                    nested_test("other") do
                        graph.configuration.columns.include_hidden = false
                        new_graph.configuration.columns.include_hidden = false
                        graph.configuration.rows.tree_source = ClusteredTree
                        new_graph.configuration.rows.tree_source = ClusteredTree
                        @test reusable_sides(graph, new_graph) == (false, false)

                        arrange_by = Float32[0 5; 1 6; 0 4]
                        graph.data.rows.arrangement.arrange_by = arrange_by
                        new_graph.data.rows.arrangement.arrange_by = arrange_by
                        @test reusable_sides(graph, new_graph) == (true, false)
                        return nothing
                    end
                end
            end

            # Groups may be given just for their gaps.
            nested_test("groups") do
                graph.data.columns.arrangement.groups.vector = [1, 1, 2, 2]
                new_graph.data.columns.arrangement.groups.vector = [1, 2, 2, 1]
                @test reusable_sides(graph, new_graph) == (true, true)
                return nothing
            end

            nested_test("slanted") do
                graph.configuration.rows.order_source = SlantedOrder
                new_graph.configuration.rows.order_source = SlantedOrder

                # The rows slant against the final order of the columns.
                nested_test("following") do
                    graph.configuration.columns.tree_source = ClusteredTree
                    new_graph.configuration.columns.tree_source = ClusteredTree

                    nested_test("other") do
                        new_graph.configuration.columns.linkage = AverageLinkage
                        @test reusable_sides(graph, new_graph) == (false, false)
                        return nothing
                    end

                    nested_test("own") do
                        new_graph.configuration.rows.dendogram_size = 40
                        @test reusable_sides(graph, new_graph) == (false, true)
                        return nothing
                    end
                end

                nested_test("jointly") do
                    graph.configuration.columns.order_source = SlantedOrder
                    new_graph.configuration.columns.order_source = SlantedOrder
                    new_graph.configuration.rows.dendogram_size = 40
                    @test reusable_sides(graph, new_graph) == (false, false)
                    return nothing
                end

                # The columns slant by their own values, so the rows follow them.
                nested_test("alone") do
                    arrange_by = Float32[0 5 1 6; 1 6 0 5]
                    graph.configuration.columns.order_source = SlantedOrder
                    new_graph.configuration.columns.order_source = SlantedOrder
                    graph.data.columns.arrangement.arrange_by = arrange_by
                    new_graph.data.columns.arrangement.arrange_by = arrange_by
                    new_graph.configuration.rows.order_source = GruvaeusWainerTreeReorder
                    @test reusable_sides(graph, new_graph) == (false, true)
                    return nothing
                end
            end

            nested_test("square") do
                matrix = Float32[
                    0 1 2;
                    7 6 5;
                    8 9 10;
                ]
                graph.data.entries.matrix = matrix
                new_graph.data.entries.matrix = matrix

                # A side copying the other one is placed (and cut) as the side it copies.
                nested_test("same") do
                    graph.configuration.rows.tree_source = ClusteredTree
                    new_graph.configuration.rows.tree_source = ClusteredTree
                    graph.configuration.columns.order_source = SameOrder
                    new_graph.configuration.columns.order_source = SameOrder

                    nested_test("other") do
                        new_graph.configuration.rows.linkage = AverageLinkage
                        @test reusable_sides(graph, new_graph) == (false, false)
                        return nothing
                    end

                    nested_test("mask") do
                        graph.data.columns.entities.mask = [true, false, true]
                        new_graph.data.columns.entities.mask = [false, true, true]
                        @test reusable_sides(graph, new_graph) == (true, true)
                        return nothing
                    end
                end

                # The rows slant for both sides while the columns copy their order, and on their own once they don't.
                nested_test("copied") do
                    graph.configuration.rows.order_source = SlantedOrder
                    new_graph.configuration.rows.order_source = SlantedOrder
                    graph.configuration.columns.order_source = SameOrder
                    @test reusable_sides(graph, new_graph) == (false, false)
                    return nothing
                end
            end
        end

        nested_test("reuse!") do
            graph.configuration.rows.tree_source = ClusteredTree
            graph.configuration.columns.tree_source = ClusteredTree
            new_graph = heatmap_graph(; entries = MatrixValuesData(; matrix = graph.data.entries.matrix))
            new_graph.configuration.rows.tree_source = ClusteredTree
            new_graph.configuration.columns.tree_source = ClusteredTree

            nested_test("both") do
                new_graph.configuration.columns.ticks_angle = 45
                @test test_reused_placement(graph, new_graph) === graph_placement(graph)
                return nothing
            end

            nested_test("neither") do
                new_graph.data.entries.matrix = reverse(graph.data.entries.matrix; dims = 2)
                graph_placement(graph)
                reuse_placement!(new_graph, graph)
                @test cached_placement(new_graph) === nothing
                return nothing
            end

            nested_test("!previous") do
                reuse_placement!(new_graph, graph)
                @test cached_placement(new_graph) === nothing
                return nothing
            end

            nested_test("!replaced") do
                placement = graph_placement(new_graph)
                graph_placement(graph)
                reuse_placement!(new_graph, graph)
                @test graph_placement(new_graph) === placement
                return nothing
            end

            nested_test("rows") do
                new_graph.configuration.columns.linkage = AverageLinkage

                nested_test("()") do
                    @test test_reused_placement(graph, new_graph).rows === graph_placement(graph).rows
                    return nothing
                end

                # The columns are clustered again without the hidden rows of the reused rows.
                nested_test("cut") do
                    mask = [true, false, true]
                    graph.data.rows.entities.mask = mask
                    new_graph.data.rows.entities.mask = mask
                    graph.configuration.rows.include_hidden = false
                    new_graph.configuration.rows.include_hidden = false
                    @test test_reused_placement(graph, new_graph).rows === graph_placement(graph).rows
                    return nothing
                end
            end

            # The rows slant against the final order of the reused columns.
            nested_test("following") do
                graph.configuration.rows.tree_source = nothing
                graph.configuration.rows.order_source = SlantedOrder
                new_graph.configuration.rows.tree_source = nothing
                new_graph.configuration.rows.order_source = SlantedOrder
                new_graph.configuration.rows.dendogram_size = 40

                nested_test("()") do
                    @test test_reused_placement(graph, new_graph).columns === graph_placement(graph).columns
                    return nothing
                end

                # The reused columns are placed again without their hidden entries, for the rows to follow.
                nested_test("cut") do
                    mask = [true, false, true, true]
                    graph.data.columns.entities.mask = mask
                    new_graph.data.columns.entities.mask = mask
                    graph.configuration.columns.include_hidden = false
                    new_graph.configuration.columns.include_hidden = false
                    @test test_reused_placement(graph, new_graph).columns === graph_placement(graph).columns
                    return nothing
                end
            end

            # The rows copy the tree of the reused columns, without their hidden entries.
            nested_test("same") do
                matrix = Float32[
                    0 1 2;
                    7 6 5;
                    8 9 10;
                ]
                mask = [true, false, true]
                for each_graph in (graph, new_graph)
                    each_graph.data.entries.matrix = matrix
                    each_graph.data.columns.entities.mask = mask
                    each_graph.configuration.columns.include_hidden = false
                    each_graph.configuration.rows.tree_source = SameTree
                end
                graph.data.rows.entities.order = [3, 2, 1]
                new_graph.data.rows.entities.order = [1, 3, 2]
                @test test_reused_placement(graph, new_graph).columns === graph_placement(graph).columns
                return nothing
            end
        end

        nested_test("same") do
            graph.data.entries.matrix = [
                0 1 2;
                7 6 5;
                8 9 10;
            ]
            graph.configuration.rows.order_source = GruvaeusWainerTreeReorder
            graph.configuration.columns.order_source = SameOrder
            @test graph_placement(graph).columns.order == graph_placement(graph).rows.order
            return nothing
        end
    end

    # Copying a side of one heatmap onto a side of another, which lays it out the same way even for other values.
    nested_test("copy") do
        # Columns 1 and 3 are close, as are 2 and 4, so a clustering pairs them.
        base = heatmap_graph(; entries = MatrixValuesData(; matrix = Float32[0 5 1 6; 0 5 1 6; 0 5 1 6]))
        base.data.columns.entities.names = ["A", "B", "C", "D"]
        base.data.columns.entities.hover_lines = [["a", "b", "c", "d"]]
        base.data.columns.arrangement.groups.vector = [1, 1, 2, 2]
        base.data.columns.arrangement.subgroups.vector = ["P", "Q", "R", "S"]
        base.data.columns.arrangement.arrange_by = Float32[0 5 1 6]
        push!(
            base.data.columns.annotations,
            AnnotationData(; values = VectorValuesData(; vector = [1, 2, 3, 4], title = "score")),
        )
        base.configuration.columns.tree_source = ClusteredTree
        base.configuration.columns.order_source = GruvaeusWainerTreeReorder
        base.configuration.columns.linkage = CompleteLinkage
        base.configuration.columns.dendogram_size = 40

        other = heatmap_graph(; entries = MatrixValuesData(; matrix = Float32[9 8 7 6; 5 4 3 2; 1 0 1 0]))

        nested_test("side") do
            copy_side!(;
                destination = columns_side(other),
                source = columns_side(base),
                placement = graph_placement(base).columns,
            )
            validate(ValidationContext(["other"]), other)

            @test graph_placement(other).columns.order == graph_placement(base).columns.order
            @test graph_placement(other).columns.hclust.merges == graph_placement(base).columns.hclust.merges
            @test other.data.columns.entities.names == ["A", "B", "C", "D"]
            @test other.data.columns.entities.names === base.data.columns.entities.names
            @test other.data.columns.annotations[1].values.vector == [1, 2, 3, 4]
            @test other.data.columns.annotations[1] !== base.data.columns.annotations[1]
            @test other.data.columns.annotations[1].values.vector === base.data.columns.annotations[1].values.vector
            @test other.configuration.columns.dendogram_size == 40

            # The inputs which computed the placement of the base have no effect on the other, so they are cleared. The
            # groups are drawn as gaps, so they are kept; the subgroups only constrained the clustering.
            @test other.configuration.columns.tree_source === nothing
            @test other.configuration.columns.order_source === nothing
            @test other.configuration.columns.linkage === nothing
            @test other.data.columns.arrangement.arrange_by === nothing
            @test other.data.columns.arrangement.groups.vector == [1, 1, 2, 2]
            @test other.data.columns.arrangement.subgroups.vector === nothing

            # The base is left as it was.
            @test base.configuration.columns.tree_source == ClusteredTree
            @test base.data.columns.arrangement.subgroups.vector == ["P", "Q", "R", "S"]
            return nothing
        end

        # Groups not drawn as gaps only constrained the clustering of the base, so they are cleared too.
        nested_test("!groups_gap") do
            base.configuration.columns.groups_gap = 0
            copy_side!(;
                destination = columns_side(other),
                source = columns_side(base),
                placement = graph_placement(base).columns,
            )
            validate(ValidationContext(["other"]), other)
            @test other.data.columns.arrangement.groups.vector === nothing
            @test graph_placement(other).columns.order == graph_placement(base).columns.order
            return nothing
        end

        # A side is copied onto the other side of the same (square) graph.
        nested_test("same") do
            square = heatmap_graph(; entries = MatrixValuesData(; matrix = Float32[0 5 1; 0 5 1; 0 5 1]))
            square.configuration.columns.order_source = GruvaeusWainerTreeReorder
            columns_placement = graph_placement(square).columns
            columns_order = columns_placement.order
            copy_side!(; destination = rows_side(square), source = columns_side(square), placement = columns_placement)
            @test graph_placement(square).rows.order == columns_order
            @test graph_placement(square).columns.order == columns_order
            return nothing
        end

        nested_test("entities") do
            base.data.columns.entities.order = [4, 3, 2, 1]
            push!(base.data.columns.entities.hover_lines, VectorHoverValues(; values = [1, 2, 3, 4], title = "n"))
            copy_entities!(; destination = columns_side(other), source = columns_side(base))
            @test other.data.columns.entities.names == ["A", "B", "C", "D"]
            @test hover_lines_texts(some_graphs_value(other.data.columns.entities.hover_lines)) ==
                  ["a<br>n: 1", "b<br>n: 2", "c<br>n: 3", "d<br>n: 4"]
            base_line = base.data.columns.entities.hover_lines[2]
            other_line = other.data.columns.entities.hover_lines[2]
            @test other_line !== base_line
            @test other_line.values === base_line.values
            @test other.data.columns.entities.order == [4, 3, 2, 1]
            return nothing
        end

        # The order of the base is given by values; the other gets the computed order instead.
        nested_test("order_by") do
            base.configuration.columns.order_source = nothing
            base.data.columns.arrangement.order_by.vector = [4, 3, 2, 1]
            copy_side!(;
                destination = columns_side(other),
                source = columns_side(base),
                placement = graph_placement(base).columns,
            )
            validate(ValidationContext(["other"]), other)
            @test graph_placement(other).columns.order == graph_placement(base).columns.order
            @test other.data.columns.arrangement.order_by.vector === nothing
            @test base.data.columns.arrangement.order_by.vector == [4, 3, 2, 1]
            return nothing
        end

        nested_test("arrangement") do
            base.data.columns.arrangement.order_by.vector = [4, 3, 2, 1]
            copy_arrangement!(; destination = columns_side(other), source = columns_side(base))
            @test other.data.columns.arrangement.groups.vector == [1, 1, 2, 2]
            @test other.data.columns.arrangement.subgroups.vector == ["P", "Q", "R", "S"]
            @test other.data.columns.arrangement.order_by.vector == [4, 3, 2, 1]
            @test other.data.columns.arrangement.arrange_by == Float32[0 5 1 6]
            @test other.data.columns.arrangement.groups !== base.data.columns.arrangement.groups
            @test other.data.columns.arrangement.order_by !== base.data.columns.arrangement.order_by
            @test other.data.columns.arrangement.order_by.vector === base.data.columns.arrangement.order_by.vector
            return nothing
        end

        nested_test("configuration") do
            copy_configuration!(; destination = columns_side(other), source = columns_side(base))
            @test other.configuration.columns.tree_source == ClusteredTree
            @test other.configuration.columns.linkage == CompleteLinkage
            @test other.configuration.columns.dendogram_line !== base.configuration.columns.dendogram_line
            return nothing
        end

        # The placement given as is, and replacing a placement already computed.
        nested_test("placement") do
            @test graph_placement(other).columns.order == 1:4
            put_placement!(columns_side(other), graph_placement(base).columns)
            @test graph_placement(other).columns.order == graph_placement(base).columns.order
            @test other.data.columns.arrangement.hclust === graph_placement(base).columns.hclust
            return nothing
        end

        # A placement without a tree gives the order alone.
        nested_test("order") do
            put_placement!(columns_side(other), SidePlacement([4, 3, 2, 1], nothing))
            @test other.data.columns.arrangement.hclust === nothing
            @test graph_placement(other).columns.order == [4, 3, 2, 1]
            return nothing
        end

        nested_test("tree") do
            put_vector_tree_data!(columns_side(other), graph_placement(base).columns.hclust)
            @test other.data.columns.arrangement.hclust === graph_placement(base).columns.hclust
            @test graph_placement(other).columns.order == graph_placement(base).columns.order
            return nothing
        end
    end

    # The distinct labels of the entries, in the order they appear in, which has one entry per label if (and only if)
    # each label covers a contiguous range of the order.
    function labels_in_order(order::AbstractVector{<:Integer}, label_per_entry::AbstractVector)::Vector
        labels = label_per_entry[order]
        return labels[[true; labels[2:end] .!= labels[1:(end - 1)]]]
    end

    nested_test("subgroups") do
        # Two columns in each of six subgroups, three subgroups in each of two groups, numbered in the opposite order
        # of their groups. The columns of the different subgroups are almost identical, so clustering them without the
        # groups interleaves the subgroups completely.
        values = reshape([Float64(1 + (index - 1) % 2) + 0.01 * div(index - 1, 2) for index in 1:12], 1, :)
        subgroups = repeat(1:6; inner = 2)
        groups = [subgroup <= 3 ? 2 : 1 for subgroup in subgroups]

        graph = heatmap_graph(; entries = MatrixValuesData(; matrix = vcat(values, values .* 2)))
        graph.data.columns.arrangement.groups.vector = groups
        graph.data.columns.arrangement.subgroups.vector = ["S$(subgroup)" for subgroup in subgroups]
        graph.configuration.columns.order_source = GruvaeusWainerTreeReorder

        nested_test("()") do
            columns_order = graph_placement(graph).columns.order

            # Each group, and each subgroup, is contiguous; the numbered groups are in the order of their numbers, and
            # the named subgroups are wherever the clustering placed them.
            @test labels_in_order(columns_order, groups) == [1, 2]
            @test length(labels_in_order(columns_order, subgroups)) == 6
            return nothing
        end

        nested_test("numbered") do
            graph.data.columns.arrangement.subgroups.vector = subgroups
            columns_order = graph_placement(graph).columns.order

            # Numbering both levels lays the columns out in the order of their (group, subgroup) pair, which is not the
            # order of the subgroups alone.
            @test labels_in_order(columns_order, groups) == [1, 2]
            @test labels_in_order(columns_order, subgroups) == [4, 5, 6, 1, 2, 3]
            return nothing
        end

        # Numbers which aren't integers order the columns the same way.
        nested_test("fractional") do
            graph.data.columns.arrangement.groups.vector = Float32.(groups) .+ 0.5f0
            graph.data.columns.arrangement.subgroups.vector = Float32.(subgroups) .* 0.5f0
            columns_order = graph_placement(graph).columns.order
            @test labels_in_order(columns_order, groups) == [1, 2]
            @test labels_in_order(columns_order, subgroups) == [4, 5, 6, 1, 2, 3]
            return nothing
        end

        # A target order only orders the columns within their numbered groups and subgroups.
        nested_test("given") do
            graph.data.columns.arrangement.subgroups.vector = subgroups
            graph.data.columns.entities.order = collect(12:-1:1)
            graph.configuration.columns.tree_source = ClusteredTree
            graph.configuration.columns.order_source = GivenOrder
            @test graph_placement(graph).columns.order == [8, 7, 10, 9, 12, 11, 2, 1, 4, 3, 6, 5]
            return nothing
        end

        # Within a numbered group, the target order of a column is its rank among the columns of the group, so the
        # positions of the columns of other groups don't weigh in.
        nested_test("ranks") do
            values = Float64[0 1 3 7 100 101 103 107]
            graph = heatmap_graph(; entries = MatrixValuesData(; matrix = vcat(values, values .* 2)))
            graph.data.columns.arrangement.groups.vector = [1, 1, 1, 1, 2, 2, 2, 2]
            graph.data.columns.entities.order = [1, 5, 6, 7, 3, 4, 8, 2]
            graph.configuration.columns.tree_source = ClusteredTree
            graph.configuration.columns.order_source = GivenOrder
            @test graph_placement(graph).columns.order == [3, 1, 2, 4, 5, 6, 7, 8]
            return nothing
        end

        # A subgroup is nested in its group, so each group may number its own subgroups the same way.
        nested_test("reused") do
            graph.data.columns.arrangement.subgroups.vector = repeat(1:3; inner = 2, outer = 2)
            columns_order = graph_placement(graph).columns.order
            @test labels_in_order(columns_order, groups) == [1, 2]
            @test length(labels_in_order(columns_order, subgroups)) == 6
            @test labels_in_order(columns_order, graph.data.columns.arrangement.subgroups.vector) == [1, 2, 3, 1, 2, 3]
            return nothing
        end

        nested_test("gaps") do
            graph.configuration.columns.subgroups_gap = 1
            columns_order = graph_placement(graph).columns.order

            # A gap between the groups, and a gap between the subgroups of each group; the boundary between the groups
            # is gapped once, as a group boundary.
            test_html(graph, "heatmap.subgroups.gaps.html")

            # The gaps are drawn, but do not change the order.
            graph.configuration.columns.subgroups_gap = 0
            reset_placement!(graph)
            @test graph_placement(graph).columns.order == columns_order
            return nothing
        end

        nested_test("invalid") do
            nested_test("groups") do
                graph.data.columns.arrangement.groups.vector = nothing
                message =
                    "ArgumentError: can't specify " *
                    "heatmap graph.data.columns.arrangement.subgroups.vector without columns.arrangement.groups.vector"
                @test_throws message validate(ValidationContext(["graph"]), graph)
            end

            nested_test("effect") do
                graph.configuration.columns.order_source = nothing
                message = "ArgumentError: no effect for specified graph.data.columns.arrangement.subgroups.vector"
                @test_throws message validate(ValidationContext(["graph"]), graph)
            end

            nested_test("gap") do
                graph.data.columns.arrangement.subgroups.vector = nothing
                graph.configuration.columns.subgroups_gap = 1
                @test_throws chomp("""
                                   can't specify heatmap graph.configuration.columns.subgroups_gap
                                   without graph.data.columns.arrangement.subgroups.vector
                                   """) validate(ValidationContext(["graph"]), graph)
            end

            nested_test("title") do
                graph.data.columns.arrangement.groups.title = "Groups"
                message = "ArgumentError: can't specify heatmap graph.data.columns.arrangement.groups.title"
                @test_throws message validate(ValidationContext(["graph"]), graph)
            end
        end
    end
end
