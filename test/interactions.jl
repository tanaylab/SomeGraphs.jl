# A Node stub of a Plotly graph element and of Plotly, for testing `SOME_GRAPHS_SCRIPT` against the gestures of a user.
# The graph holds the figure's `data` and `layout`, and the `_fullLayout` the script reads (the plot area's `_size`, and
# each axis' `range`, `domain` and `_length`), derived from the layout at each render. Plotly's `relayout`, `update` and
# `restyle` apply their changes, record their paths in the graph's `writes`, draw the graph and emit their events, as
# Plotly does. An axis with `autorange` shows the range of its `autorangeoptions` clip, or else a range neither built
# nor patched (Plotly's own pick from the data). More than `MAX_WRITES` writes in a row is an error (a loop).
const PLOTLY_STUB_SCRIPT = """
    const MAX_WRITES = 100;

    // Set the value at a dotted `path` (e.g. "xaxis.range[0]" or "annotations[2].ax") of an `object`, making any
    // missing array (for an index) or object on the way.
    function set_path(object, path, value) {
      const parts = path.split(/[.[\\]]/).filter((part) => part !== "");
      const last = parts.pop();
      let target = object;
      parts.forEach((part, index) => {
        const next = index + 1 < parts.length ? parts[index + 1] : last;
        target[part] ??= /^[0-9]+\$/.test(next) ? [] : {};
        target = target[part];
      });
      target[last] = value;
    }

    // Apply a layout `update` of the `graph`. Setting either end of an axis' range turns its `autorange` off.
    function apply_layout_update(graph, update) {
      for (const [path, value] of Object.entries(update)) {
        if (path !== "_doNotReportToPy") {
          set_path(graph.layout, path, value);
          const match = path.match(/^([xy]axis[0-9]*)\\.range/);
          if (match) {
            graph.layout[match[1]].autorange = false;
          }
        }
      }
    }

    // Apply a data `update` of the traces of the `graph` at the `indices` (all, if none): each value is per trace.
    function apply_data_update(graph, update, indices) {
      const trace_indices = indices ?? graph.data.map((_trace, index) => index);
      for (const [path, values] of Object.entries(update)) {
        if (path !== "_doNotReportToPy") {
          trace_indices.forEach((trace_index, position) => {
            set_path(graph.data[trace_index], path, Array.isArray(values) ? values[position] : values);
          });
        }
      }
    }

    // A graph element drawing the `figure` with a plot area of the `size` (`w`, `h`, `l`, `t`).
    function stub_graph(figure, size) {
      const handlers = {};
      const graph = {
        data: figure.data,
        layout: figure.layout,
        size: { ...size },
        writes: [],
        on: (event, handler) => (handlers[event] ??= []).push(handler),
        emit: (event, data) => (handlers[event] || []).slice().forEach((handler) => handler(data)),
      };
      // The range of each axis as last explicitly given, and the range shown while it is on `autorange` since.
      const given_ranges = {};
      const auto_ranges = {};
      graph.render = () => {
        const full_layout = { _size: { ...graph.size } };
        for (const [key, axis] of Object.entries(graph.layout)) {
          if (/^[xy]axis[0-9]*\$/.test(key) && axis) {
            const domain = axis.domain || [0, 1];
            let range = axis.range;
            if (axis.autorange || !range) {
              const options = axis.autorangeoptions || {};
              if (options.clipmin !== undefined && options.clipmax !== undefined) {
                range = [options.clipmin, options.clipmax];
              } else {
                const given = given_ranges[key] || [0, 1];
                auto_ranges[key] ??= [given[0] - 0.123, given[1] + 0.123];
                range = auto_ranges[key];
              }
            } else {
              given_ranges[key] = range.slice();
              delete auto_ranges[key];
            }
            const is_x = key.startsWith("x");
            const length = (domain[1] - domain[0]) * (is_x ? graph.size.w : graph.size.h);
            const [low, high] = range;
            full_layout[key] = {
              range: range.slice(),
              domain: domain.slice(),
              _length: length,
              // Plotly's map of a value to pixels along the axis, from its left (or top) end.
              l2p: (value) => ((is_x ? value - low : high - value) / (high - low)) * length,
            };
          }
        }
        graph._fullLayout = full_layout;
        graph.emit("plotly_afterplot");
      };
      // The range of each axis of the layout, or "autorange" (as an axis without a range is).
      graph.ranges = () =>
        Object.fromEntries(Object.entries(graph.layout)
          .filter(([key, axis]) => /^[xy]axis[0-9]*\$/.test(key) && axis)
          .map(([key, axis]) => [key, axis.autorange || !axis.range ? "autorange" : axis.range]));
      return graph;
    }

    // Plotly, drawing the `graph`.
    function stub_plotly(graph) {
      const record = (kind, paths) => {
        graph.writes.push({ kind, paths: paths.filter((path) => path !== "_doNotReportToPy") });
        if (graph.writes.length > MAX_WRITES) {
          throw new Error("more than " + MAX_WRITES + " writes in a row (a loop)");
        }
      };
      return {
        relayout: (target, update) => {
          record("relayout", Object.keys(update));
          apply_layout_update(target, update);
          target.render();
          target.emit("plotly_relayout", update);
          return Promise.resolve();
        },
        update: (target, data_update, layout_update, indices) => {
          record("update", Object.keys(data_update || {}).map((path) => "data:" + path)
            .concat(Object.keys(layout_update || {})));
          apply_data_update(target, data_update || {}, indices);
          apply_layout_update(target, layout_update || {});
          target.render();
          target.emit("plotly_update", { data: data_update, layout: layout_update });
          return Promise.resolve();
        },
        restyle: (target, update, indices) => {
          record("restyle", Object.keys(update).map((path) => "data:" + path));
          apply_data_update(target, update, indices);
          target.render();
          target.emit("plotly_restyle", [update, indices]);
          return Promise.resolve();
        },
      };
    }
    """

# The gestures of a user, each as Plotly 4.1.1 reports it (recorded in a browser): it changes the layout or the data,
# draws the graph (`plotly_afterplot`), then emits its event. Each returns the layout update it made. The `main_axes`
# of a graph are those of its first trace, except any which can't be zoomed. A box zoom, a pan, the wheel and the zoom
# buttons all set both ends of each range. Autoscale and a reset set every axis which can be zoomed: autoscale to
# `autorange`, a reset (a double click, or the "Reset axes" button) to the figure as built.
const GESTURES_SCRIPT = """
    function gesture_relayout(graph, update) {
      apply_layout_update(graph, update);
      graph.render();
      graph.emit("plotly_relayout", update);
      return update;
    }

    function zoomable_axes(graph) {
      return Object.keys(graph.layout).filter((key) =>
        /^[xy]axis[0-9]*\$/.test(key) && graph.layout[key] && graph.layout[key].fixedrange !== true);
    }

    function main_axes(graph) {
      const trace = graph.data[0];
      const axes = [(trace.xaxis || "x").replace(/^x/, "xaxis"), (trace.yaxis || "y").replace(/^y/, "yaxis")];
      return axes.filter((axis) => zoomable_axes(graph).includes(axis));
    }

    function zoom(graph) {
      const update = {};
      for (const axis of main_axes(graph)) {
        const [low, high] = graph._fullLayout[axis].range;
        update[axis + ".range[0]"] = low + (high - low) * 0.3;
        update[axis + ".range[1]"] = low + (high - low) * 0.6;
      }
      return gesture_relayout(graph, update);
    }

    function autoscale(graph) {
      const update = Object.fromEntries(zoomable_axes(graph).map((axis) => [axis + ".autorange", true]));
      return gesture_relayout(graph, update);
    }

    function reset(graph, built_layout) {
      graph.emit("plotly_doubleclick");
      const update = {};
      for (const axis of zoomable_axes(graph)) {
        const built = built_layout[axis];
        if (built.autorange || !built.range) {
          update[axis + ".autorange"] = true;
        } else {
          update[axis + ".range"] = built.range.slice();
        }
      }
      return gesture_relayout(graph, update);
    }

    function resize(graph) {
      graph.size.w *= 1.25;
      graph.size.h *= 1.25;
      graph.emit("plotly_autosize");
      return gesture_relayout(graph, { autosize: true });
    }

    function legend_click(graph) {
      graph.emit("plotly_legendclick", { curveNumber: 0 });
      graph.data[0].visible = "legendonly";
      graph.render();
      graph.emit("plotly_restyle", [{ visible: ["legendonly"] }, [0]]);
      return {};
    }

    function select(graph) {
      const range = {};
      for (const axis of main_axes(graph)) {
        const [low, high] = graph._fullLayout[axis].range;
        range[axis.replace("axis", "")] = [low + (high - low) * 0.2, low + (high - low) * 0.8];
      }
      graph.emit("plotly_selected", { range, points: [] });
      return gesture_relayout(graph, { selections: [{ type: "rect" }] });
    }
    """

# The result of a `gesture` (a call of a function of `GESTURES_SCRIPT`, e.g. `zoom(graph)`) on the scripted figure of a
# `graph`, drawn by the stub after `SOME_GRAPHS_SCRIPT` is attached to it: the `ranges` right after attaching, the
# layout `update` the gesture made, the script's `gesture_writes` (made in response) and `render_writes` (made by one
# more render, which changes nothing), the `final_ranges`, and the `error` thrown (if any).
function gesture_writes(graph::Graph, gesture::AbstractString)::Dict{String, Any}
    figure_json = graph_to_json(graph; kind = ScriptedFigure)
    plot = graph.sizes.plot
    program = """
        $(SOME_GRAPHS_SCRIPT)
        $(PLOTLY_STUB_SCRIPT)
        $(GESTURES_SCRIPT)
        const figure = $(figure_json);
        const built_layout = JSON.parse(JSON.stringify(figure.layout));
        const graph =
          stub_graph(figure, { w: $(plot.width), h: $(plot.height), l: $(plot.left), t: $(plot.top) });
        const plotly = stub_plotly(graph);
        const result = { error: null };
        try {
          graph.render();
          some_graphs_attach(graph, plotly);
          result.ranges = graph.ranges();
          graph.writes = [];
          result.update = $(gesture);
          result.gesture_writes = graph.writes;
          graph.writes = [];
          graph.render();
          result.render_writes = graph.writes;
          result.final_ranges = graph.ranges();
        } catch (error) {
          result.error = String((error && error.stack) || error);
        }
        console.log(JSON.stringify(result));
        """
    return JSON.parse(read(`$(NodeJS_22_jll.node()) -e $(program)`, String))
end

# The axis whose range a layout `path` changes (`"xaxis2"` for `"xaxis2.range[0]"` or `"xaxis2.autorange"`), if any.
function range_path_axis(path::AbstractString)::Maybe{AbstractString}
    matched = match(r"^([xy]axis[0-9]*)\.(range|autorange)", path)
    return matched === nothing ? nothing : matched.captures[1]
end

# The axes whose ranges any of the layout `paths` change.
function range_paths_axes(paths::AbstractVector)::Set{AbstractString}
    return Set{AbstractString}(axis for axis in range_path_axis.(paths) if axis !== nothing)
end

# Test the script's response to each gesture on a `graph`: nothing raises; one more render writes nothing (no loop); the
# script never writes over a range the gesture set; a zoom holds; a reset goes back to the ranges right after attaching.
function test_gestures(graph::Graph; has_legend::Bool)::Nothing
    gestures = ["zoom(graph)", "autoscale(graph)", "reset(graph, built_layout)", "resize(graph)", "select(graph)"]
    if has_legend
        push!(gestures, "legend_click(graph)")
    end
    for gesture in gestures
        result = gesture_writes(graph, gesture)
        @test result["error"] === nothing
        if result["error"] === nothing
            @test result["render_writes"] == []
            update = result["update"]
            gesture_axes = range_paths_axes(collect(keys(update)))
            written_axes = union(
                Set{AbstractString}(),
                (range_paths_axes(write["paths"]) for write in result["gesture_writes"])...,
            )
            if startswith(gesture, "reset")
                @test result["final_ranges"] == result["ranges"]
            else
                @test isempty(intersect(gesture_axes, written_axes))
            end
            if startswith(gesture, "zoom")
                @test !isempty(gesture_axes)
                for axis in gesture_axes
                    @test result["final_ranges"][axis] == [update["$(axis).range[0]"], update["$(axis).range[1]"]]
                end
            end
        end
    end
    return nothing
end

# Same scale points with labels, categorical colors in a legend, and axis lines at zero.
function interactions_points_graph()::PointsGraph
    graph = points_graph(;
        x = VectorValuesData(; vector = collect(0:10) .* 10),
        y = VectorValuesData(; vector = collect(0:10) .^ 2),
    )
    graph.configuration.same_scale = true
    graph.configuration.x_axis.position = ZeroPosition
    graph.configuration.y_axis.position = ZeroPosition
    graph.data.points.entities.names = ["A", "B", "C", "D", "E", "F", "G", "H", "I", "J", "K"]
    graph.data.points.label_directions = [
        UpDirection,
        nothing,
        AwayFromRisingDiagonalDirection,
        nothing,
        nothing,
        DownRightDirection,
        nothing,
        nothing,
        nothing,
        nothing,
        AwayFromRisingDiagonalDirection,
    ]
    graph.configuration.points.colors.palette = Dict("Foo" => "red", "Bar" => "green")
    graph.configuration.points.colors.legend.show = true
    graph.data.points.colors.vector = ["Foo", "Bar", "Foo", "Bar", "Foo", "Bar", "Foo", "Bar", "Foo", "Bar", "Foo"]
    return graph
end

# Two lines in a legend.
function interactions_lines_graph()::LinesGraph
    graph = lines_graph(;
        lines = [
            LineData(;
                x = VectorValuesData(; vector = collect(0:10) .* 10),
                y = VectorValuesData(; vector = collect(0:10) .^ 2),
                name = "one",
            ),
            LineData(;
                x = VectorValuesData(; vector = [0, 90]),
                y = VectorValuesData(; vector = [50, 0]),
                name = "two",
            ),
        ],
    )
    graph.configuration.legend.show = true
    return graph
end

# A heatmap with groups (gaps), annotations and dendograms on both sides.
function interactions_heatmap_graph()::HeatmapGraph
    graph = heatmap_graph(; entries = MatrixValuesData(; matrix = [
        0 1 2 3;
        7 6 5 4;
        8 9 10 11;
    ]))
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
    graph.configuration.rows.order_source = GruvaeusWainerTreeReorder
    graph.configuration.rows.dendogram_size = 80
    graph.configuration.columns.dendogram_size = 80
    graph.data.rows.arrangement.groups.vector = [1, 2, 2]
    graph.data.columns.arrangement.groups.vector = [1, 1, 2, 3]
    graph.data.rows.entities.names = ["X", "Y", "Z"]
    graph.data.columns.entities.names = ["A", "B", "C", "D"]
    return graph
end

# Bars with an annotation.
function interactions_bars_graph()::BarsGraph
    graph = bars_graph(; values = VectorValuesData(; vector = collect(0:3) .- 1))
    graph.data.annotations = [AnnotationData(; values = VectorValuesData(; vector = [1, 0.5, 0, 1], title = "score"))]
    return graph
end

# Two distributions side by side (a separate distribution has no legend).
function interactions_distributions_graph()::DistributionsGraph
    return distributions_graph(;
        distributions = [
            DistributionData(;
                values = VectorValuesData(; vector = [0.75, 5.25, 5.5, 6, 6.2, 6.6, 7.5, 10, 16]),
                name = "one",
            ),
            DistributionData(; values = VectorValuesData(; vector = [4, 5, 5, 6, 7, 7, 7, 8, 12]), name = "two"),
        ],
    )
end

nested_test("interactions") do
    nested_test("points") do
        test_gestures(interactions_points_graph(); has_legend = true)
        return nothing
    end

    nested_test("lines") do
        test_gestures(interactions_lines_graph(); has_legend = true)
        return nothing
    end

    nested_test("heatmap") do
        test_gestures(interactions_heatmap_graph(); has_legend = false)
        return nothing
    end

    nested_test("bars") do
        test_gestures(interactions_bars_graph(); has_legend = false)
        return nothing
    end

    nested_test("distributions") do
        test_gestures(interactions_distributions_graph(); has_legend = false)
        return nothing
    end
end
