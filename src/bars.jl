"""
Graphs for showing bars.
"""
module Bars

export BarsConfiguration
export BarsGraph
export BarsGraphConfiguration
export BarsGraphData
export SeriesBarsGraph
export SeriesBarsGraphConfiguration
export SeriesBarsGraphData
export SeriesData
export bars_graph
export series_bars_graph

using ..Common
using ..Utilities
using ..Validations

using PlotlyBase

import ..Common.AxisFacts
import ..Common.NOT_POSITIONED_REASON
import ..Common.categorical_colors_dict
import ..Common.sub_graphs_gap
import ..Common.validate_axis_fields
import ..Common.validate_entities_order
import ..Common.validate_hover_lines_length
import ..Common.validate_some_are_shown
import ..Common.visit_graph_fields
import ..Utilities.AXIS_TITLE_STANDOFF
import ..Utilities.CATEGORICAL_LEGEND_ORDER
import ..Utilities.PLOTLY_ANNOTATION_PADDING
import ..Utilities.PixelPatches
import ..Utilities.PixelsSpent
import ..Utilities.SidePanelItem
import ..Utilities.add_labels!
import ..Utilities.add_pixel_patch!
import ..Utilities.add_pixel_scalar!
import ..Utilities.add_sub_graph_domain_pixel_patch!
import ..Utilities.annotation_stack_position
import ..Utilities.annotations_names_anchor
import ..Utilities.data_gaps
import ..Utilities.data_leading_overheads
import ..Utilities.data_overheads
import ..Utilities.finalize_layout
import ..Utilities.graph_values_orientation
import ..Utilities.least_net_data_size
import ..Utilities.legend_side_panel_items
import ..Utilities.plotly_font
import ..Utilities.rotated_label_extent
import ..Utilities.scaled_zero
import ..Utilities.set_layout_pixel_patches!
import ..Utilities.set_layout_ui_revision!
import ..Utilities.slanted_tick_labels_overlap_shifts
import ..Utilities.sub_graphs_gaps
import ..Utilities.sub_graphs_overheads
import ..Utilities.tick_labels_gap
import ..Utilities.tick_labels_reach_before_start
import ..Utilities.trace_uid
import ..Utilities.vector_length
import ..Validations.Maybe

"""
    @kwdef mutable struct BarsConfiguration <: Validated
        gap::Int = 2
    end

Configure the bars of a bars graph. The `gap` is the pixels between adjacent bars. The gaps are part of the data area,
so many bars need a wide enough plot (see [`FigureConfiguration`](@ref)).
"""
@kwdef mutable struct BarsConfiguration <: Validated
    gap::Int = 2
end

function Common.visit_graph_parts(visitor::Function, part::BarsConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, configuration::BarsConfiguration)::Nothing
    validate_in(context, "gap") do
        return validate_is_at_least(context, configuration.gap, 0)
    end

    return nothing
end

"""
    @kwdef mutable struct BarsGraphConfiguration <: AbstractGraphConfiguration
        figure::FigureConfiguration = FigureConfiguration()
        value_axis::AxisConfiguration = AxisConfiguration()
        bar_axis::AxisConfiguration = AxisConfiguration(; position = ZeroPosition)
        value_bands::BandsConfiguration = BandsConfiguration()
        values_orientation::ValuesOrientation = VerticalValues
        colors::ColorsConfiguration = ColorsConfiguration()
        bars::BarsConfiguration = BarsConfiguration()
        annotations::AnnotationSize = AnnotationSize()
        annotations_font::FontConfiguration = FontConfiguration(; size = 12, is_bold = true)
    end

Configure a graph for showing a single series of bars.

By default the values are the `y` axis (`VerticalValues`). You can flip the axes using the `values_orientation`. You can
specify bands for this axis using `value_bands`. The `bars` configure the bars themselves (see
[`BarsConfiguration`](@ref)). The `colors` is used to control the color of the bars (if not specified, chosen
automatically by Plotly), in combination with the data bar colors (if any). A bars graph has no legend, so the colors'
`legend` can only be shown for continuous colors (in a color scale). The `annotations` are the sizes of the
annotations shown next to the bars, and the `annotations_font` is the font of their titles.

The `bar_axis` shows the names of the bars. It isn't numeric, so its `scale`, `show_grid` and `grid_color` have no
effect, and specifying them is an error (see [`is_relevant_field`](@ref)). The names are always at the plot's edge. Its
`position` (see [`AxisPosition`](@ref)) draws a line across the bars: by default (`ZeroPosition`) at the zero of the
values, which is where a bar is measured from. Then the `value_axis` always shows zero, however far from it the values
are, so the bars show their sizes rather than their differences. Setting an explicit `value_axis.scale.minimum` (or
`maximum`) overrides this. A log scale never reaches zero, so there a bar is measured from the smallest value shown, and
the line is drawn there. A `MinimumPosition` draws the line at the plot's edge, under the bars, and an `EdgePosition`
draws none. A `ValuePosition` isn't supported. The `value_axis` isn't positioned, so its `position` and `position_value`
have no effect.
"""
@kwdef mutable struct BarsGraphConfiguration <: AbstractGraphConfiguration
    figure::FigureConfiguration = FigureConfiguration()
    value_axis::AxisConfiguration = AxisConfiguration()
    bar_axis::AxisConfiguration = AxisConfiguration(; position = ZeroPosition)
    value_bands::BandsConfiguration = BandsConfiguration()
    values_orientation::ValuesOrientation = VerticalValues
    colors::ColorsConfiguration = ColorsConfiguration()
    bars::BarsConfiguration = BarsConfiguration()
    annotations::AnnotationSize = AnnotationSize()
    annotations_font::FontConfiguration = FontConfiguration(; size = 12, is_bold = true)
end

function Common.visit_graph_parts(visitor::Function, part::BarsGraphConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Common.axis_facts(::BarsGraphConfiguration, axis_field::Symbol)::AxisFacts
    return bars_axis_facts(axis_field)
end

# The facts of an axis of a bars graph: the value axis isn't positioned, and the bar axis shows the names of the bars.
function bars_axis_facts(axis_field::Symbol)::AxisFacts
    if axis_field == :value_axis
        return AxisFacts(; not_positioned_reason = NOT_POSITIONED_REASON)
    else
        @assert axis_field == :bar_axis
        return AxisFacts(; not_numeric_reason = "for the names of the bars")
    end
end

# Validate the axes of a bars graph's `configuration` (a `BarsGraphConfiguration` or a `SeriesBarsGraphConfiguration`).
# The bar axis shows the names of the bars, so it can't be at a value.
function validate_bars_axes(context::ValidationContext, configuration::AbstractGraphConfiguration)::Nothing  # NOFLOSS
    validate_field(context, "value_axis", configuration.value_axis)
    validate_axis_fields(context, configuration, "value_axis")

    validate_field(context, "bar_axis", configuration.bar_axis)
    if configuration.bar_axis.position == ValuePosition
        throw(ArgumentError("unsupported $(location(context)).bar_axis.position: ValuePosition"))
    end
    validate_axis_fields(context, configuration, "bar_axis")

    return nothing
end

function Validations.validate(context::ValidationContext, configuration::BarsGraphConfiguration)::Nothing
    validate_field(context, "figure", configuration.figure)
    validate_bars_axes(context, configuration)
    validate_field(context, "value_bands", configuration.value_bands)
    validate_field(context, "colors", configuration.colors)
    validate_field(context, "bars", configuration.bars)
    validate_field(context, "annotations", configuration.annotations)
    validate_field(context, "annotations_font", configuration.annotations_font)

    if configuration.colors.legend.show && configuration.colors.palette isa CategoricalColors
        throw(
            ArgumentError(
                "can't specify $(location(context)).colors.legend.show\n" *
                "for a categorical $(location(context)).colors.palette",
            ),
        )
    end

    return nothing
end

"""
    @kwdef mutable struct BarsGraphData <: AbstractGraphData
        figure_title::Maybe{String} = nothing
        values::VectorValuesData = VectorValuesData()
        bars::VectorEntitiesData = VectorEntitiesData()
        colors::VectorValuesData = VectorValuesData()
        annotations::Vector{AnnotationData} = AnnotationData[]
        annotations_order::Maybe{Vector{Int32}} = nothing
        value_bands::BandsData = BandsData()
    end

The data for a graph of a single series of bars.

The `values` are required and numeric, one per bar; their title is the value axis title. The `bars` hold the names,
hovers, mask and order of the bars; their names are shown as the bar axis ticks, masked bars are left out of the graph,
and the order (if any) is the order of the bars along the bar axis. The `colors` are optional (typically all bars have
the same color); their title is the title of the color scale. You can even add annotations to the bars. They are shown
in reading order: left to right, or top to bottom.

If `annotations_order` is specified, the annotations are shown in that order. It describes all the annotations,
including the ones that are not `is_shown`.
"""
@kwdef mutable struct BarsGraphData <: AbstractGraphData
    figure_title::Maybe{String} = nothing
    values::VectorValuesData = VectorValuesData()
    bars::VectorEntitiesData = VectorEntitiesData()
    colors::VectorValuesData = VectorValuesData()
    annotations::Vector{AnnotationData} = AnnotationData[]
    annotations_order::Maybe{Vector{Int32}} = nothing
    value_bands::BandsData = BandsData()
end

function Common.visit_graph_parts(visitor::Function, part::BarsGraphData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, data::BarsGraphData)::Nothing
    validate_numeric_values(context, "values.vector", data.values.vector; is_required = true)

    values = data.values.vector
    @assert values !== nothing
    validate_vector_is_not_empty(context, "values.vector", values)
    n_bars = vector_length(values)

    validate_vector_length(context, "bars.names", data.bars.names, "values.vector", n_bars)
    validate_hover_lines_length(context, "bars", data.bars.hover_lines, "values.vector", n_bars)
    validate_vector_length(context, "bars.mask", data.bars.mask, "values.vector", n_bars)
    validate_mask_is_not_empty(context, "bars.mask", data.bars.mask)
    validate_entities_order(context, "bars", data.bars, "values.vector", n_bars; is_ordered = true)
    validate_vector_length(context, "colors.vector", data.colors.vector, "values.vector", n_bars)
    validate_vector_is_finite(context, "colors.vector", data.colors.vector)

    validate_vector_entries(context, "annotations", data.annotations) do _, annotation
        validate(context, annotation, "values.vector", n_bars, data.bars.mask)
        return nothing
    end
    validate_vector_length(
        context,
        "annotations_order",
        data.annotations_order,
        "annotations",
        length(data.annotations),
    )

    return nothing
end

"""
A graph showing a single series of bars. See [`BarsGraphData`](@ref) and [`BarsGraphConfiguration`](@ref).
"""
const BarsGraph = Graph{BarsGraphData, BarsGraphConfiguration}

"""
    function bars_graph(;
        [figure_title::Maybe{AbstractString} = nothing,
        values::VectorValuesData = VectorValuesData(),
        bars::VectorEntitiesData = VectorEntitiesData(),
        colors::VectorValuesData = VectorValuesData(),
        annotations::AbstractVector{AnnotationData} = AnnotationData[],
        annotations_order::Maybe{AbstractVector{<:Integer}} = nothing,
        value_bands::BandsData = BandsData(),
        configuration::BarsGraphConfiguration = BarsGraphConfiguration()]
    )::BarsGraph

Create a [`BarsGraph`](@ref) by initializing only the [`BarsGraphData`](@ref) fields (with an optional
[`BarsGraphConfiguration`](@ref)).
"""
function bars_graph(;
    figure_title::Maybe{AbstractString} = nothing,
    values::VectorValuesData = VectorValuesData(),
    bars::VectorEntitiesData = VectorEntitiesData(),
    colors::VectorValuesData = VectorValuesData(),
    annotations::AbstractVector{AnnotationData} = AnnotationData[],
    annotations_order::Maybe{AbstractVector{<:Integer}} = nothing,
    value_bands::BandsData = BandsData(),
    configuration::BarsGraphConfiguration = BarsGraphConfiguration(),
)::BarsGraph
    return BarsGraph(
        BarsGraphData(; figure_title, values, bars, colors, annotations, annotations_order, value_bands),
        configuration,
    )
end

function Common.validate_graph(graph::BarsGraph)::Nothing
    validate_values(
        ValidationContext(["graph.data.values.vector"]),
        numeric_values(graph.data.values),
        ValidationContext(["graph.configuration.value_axis"]),
        graph.configuration.value_axis,
    )

    validate_colors(
        ValidationContext(["graph.data.colors.vector"]),
        graph.data.colors.vector,
        ValidationContext(["graph.configuration.colors"]),
        graph.configuration.colors,
        graph.data.bars.mask,
    )

    validate_graph_bands(
        "value_bands",
        graph.configuration.value_bands,
        graph.data.value_bands,
        graph.configuration.value_axis,
    )

    return nothing
end

function data_overheads(graph::BarsGraph)::PixelsSpent
    # The annotations are stacked along the value axis.
    overheads = sub_graphs_overheads(;
        n_annotations = length(displayed_annotations(graph.data.annotations, graph.data.annotations_order)),
        annotation_size = graph.configuration.annotations,
        extra_data_gap = annotations_extra_gap(graph),
    )
    if graph.configuration.values_orientation == VerticalValues
        return PixelsSpent(Pair{String, Int}[], overheads)
    else
        return PixelsSpent(overheads, Pair{String, Int}[])
    end
end

function data_leading_overheads(graph::BarsGraph)::PixelSize
    # The annotations are at the start of the value axis: left of the bars if it is horizontal, else below them.
    if graph.configuration.values_orientation == VerticalValues
        return PixelSize(0, 0)
    else
        return PixelSize(sum(last, data_overheads(graph).width; init = 0), 0)
    end
end

function data_gaps(graph::BarsGraph)::PixelsSpent
    return bars_gaps(graph)
end

# The number of positions of the bars of a `graph` along the bar axis: one per shown bar.
function n_bar_positions(graph::BarsGraph)::Int
    mask = graph.data.bars.mask
    values = graph.data.values.vector
    @assert values !== nothing
    return mask === nothing ? vector_length(values) : count(mask)
end

# The ranges of the scaled values of the value axes of a `graph`, before an explicit range of the axis applies: the
# `common` one, and (for series bars with several value axes) the `specific` one of each axis. A bars graph has one
# value axis, covering the shown values, the hidden ones (unless its scale leaves them out), and 0 if the bar axis'
# line is at zero.
function implicit_value_ranges(graph::BarsGraph)::@NamedTuple{common::MaybeRange, specific::Maybe{Vector{MaybeRange}}}
    scale = graph.configuration.value_axis.scale
    values = numeric_values(graph.data.values)
    @assert values !== nothing
    mask = graph.data.bars.mask
    common = MaybeRange()
    collect_range!(common, scale_axis_values(scale, masked_values(values, mask, graph.data.bars.order); clamp = false))
    collect_hidden_range!(common, scale, scale_axis_values(scale, values; clamp = false), mask)
    collect_zero_range!(common, graph.configuration.value_axis, graph.configuration.bar_axis)
    return (; common, specific = nothing)
end

function Common.graph_to_figure(graph::BarsGraph; kind::FigureKind = PlainFigure)::PlotlyFigure
    validate(ValidationContext(["graph"]), graph)

    traces = Vector{GenericTrace}()

    annotations_data = displayed_annotations(graph.data.annotations, graph.data.annotations_order)

    implicit_values_range = implicit_value_ranges(graph).common

    values = numeric_values(graph.data.values)
    @assert values !== nothing
    n_bars = vector_length(values)
    mask = graph.data.bars.mask
    order = graph.data.bars.order

    # Default names are given before masking so hidden bars do not shift the names of the rest.
    default_names = prefer_data(graph.data.bars.names, string.(1:n_bars))
    names = masked_values(default_names, mask, order)
    hovers =
        masked_values(entities_hovers(graph.data.bars; names_title = graph.configuration.bar_axis.title), mask, order)

    next_colors_scale_index = [1]
    colors = configured_colors(;
        colors_configuration = graph.configuration.colors,
        colors_title = prefer_data(graph.data.colors.title, graph.configuration.colors.title),
        colors_values = graph.data.colors.vector,
        next_colors_scale_index,
        mask,
    )

    push_bar_trace!(;
        traces,
        uid = trace_uid("Bars", nothing, nothing),
        sub_graph = SubGraph(;
            index = 1,
            n_graphs = 1,
            graphs_gap = nothing,
            n_annotations = length(annotations_data),
            annotation_size = graph.configuration.annotations,
        ),
        values = masked_values(values, mask, order),
        value_axis = graph.configuration.value_axis,
        values_orientation = graph.configuration.values_orientation,
        color = prefer_data(masked_values(colors.final_colors_values, mask, order), colors.colors_configuration.fixed),
        hovers,
        names,
        show_in_legend = false,
        colors_scale_index = colors.colors_scale_index,
    )

    has_legend_only_traces = [false]
    annotations_colors = push_annotations_traces!(;
        traces,
        role = "Annotation",
        names = default_names,
        show_grid = graph.configuration.value_axis.show_grid,
        values_orientation = graph.configuration.values_orientation,
        next_colors_scale_index,
        has_legend_only_traces,
        next_legend_index = [0],
        annotations_data,
        annotation_size = graph.configuration.annotations,
        entries_hovers = entities_hovers(graph.data.bars; names_title = graph.configuration.bar_axis.title),
        mask,
        order = masked_values(collect(1:n_bars), mask, order),
    )

    # Each pass of the layout records its own pixel patches; the last pass is the final one.
    final_pixel_patches = Ref{Maybe{PixelPatches}}(nothing)
    layout = finalize_layout(graph) do graph, plot_size
        final_pixel_patches[] = kind === ScriptedFigure ? PixelPatches() : nothing
        return bars_layout(;
            graph,
            has_tick_names = graph.data.bars.names !== nothing,
            series_legend_labels = String[],
            has_hovers = hovers !== nothing,
            implicit_values_range,
            colors,
            annotations_colors,
            has_legend_only_traces,
            plot_size,
            pixel_patches = final_pixel_patches[],
        )
    end
    set_layout_pixel_patches!(layout, final_pixel_patches[])
    set_layout_ui_revision!(layout, graph, kind)

    return plotly_figure(traces, layout)
end

"""
    @kwdef mutable struct SeriesBarsGraphConfiguration <: AbstractGraphConfiguration
        figure::FigureConfiguration = FigureConfiguration()
        value_axis::AxisConfiguration = AxisConfiguration()
        bar_axis::AxisConfiguration = AxisConfiguration(; position = ZeroPosition)
        values_orientation::ValuesOrientation = VerticalValues
        bars::BarsConfiguration = BarsConfiguration()
        annotations::AnnotationSize = AnnotationSize()
        annotations_font::FontConfiguration = FontConfiguration(; size = 12, is_bold = true)
        sub_graphs::SubGraphsConfiguration = SubGraphsConfiguration()
        stacking::Maybe{Stacking} = nothing
        mirrored::Bool = false
    end

Configure a graph for showing multiple series of bars.

This is similar to [`BarsGraphConfiguration`](@ref), without the `colors` and `value_bands` (the colors of the bars are
those of their series), and with an optional `stacking` for stacking the bars of the different series on top of each
other. Alternatively, setting `sub_graphs.separate` will plot each series in its own separate sub-graph (see
[`SubGraphsConfiguration`](@ref)); stacking can't be combined with separate sub-graphs. If neither is specified, then
the bars will be shown in groups (adjacent to each other) with the `bars.gap` between the groups. Stacking can't be
combined with a log `value_axis`.

The `bar_axis` and the `value_axis` are as in [`BarsGraphConfiguration`](@ref). With a `ZeroPosition` of the
`bar_axis`, the line is drawn at zero in each value axis.

If `mirrored`, the series are read in pairs, so their number must be even. The 1st series of each pair grows to the left
(or down) and the 2nd to the right (or up), away from the bar axis they share - a butterfly graph. Each pair therefore
needs a value axis per side, and both of them show the same range, so the two sides are drawn to the same scale.
Without separate sub-graphs all the pairs share the same two value axes and are shown as groups (or stacked, given
`stacking`). With them, each pair is a sub-graph, with two value axes of its own, and the `sub_graphs.gap` separates the
pairs.
"""
@kwdef mutable struct SeriesBarsGraphConfiguration <: AbstractGraphConfiguration
    figure::FigureConfiguration = FigureConfiguration()
    value_axis::AxisConfiguration = AxisConfiguration()
    bar_axis::AxisConfiguration = AxisConfiguration(; position = ZeroPosition)
    values_orientation::ValuesOrientation = VerticalValues
    bars::BarsConfiguration = BarsConfiguration()
    annotations::AnnotationSize = AnnotationSize()
    annotations_font::FontConfiguration = FontConfiguration(; size = 12, is_bold = true)
    sub_graphs::SubGraphsConfiguration = SubGraphsConfiguration()
    stacking::Maybe{Stacking} = nothing
    mirrored::Bool = false
end

function Common.visit_graph_parts(visitor::Function, part::SeriesBarsGraphConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Common.axis_facts(::SeriesBarsGraphConfiguration, axis_field::Symbol)::AxisFacts
    return bars_axis_facts(axis_field)
end

function Validations.validate(context::ValidationContext, configuration::SeriesBarsGraphConfiguration)::Nothing
    validate_field(context, "figure", configuration.figure)
    validate_bars_axes(context, configuration)
    validate_field(context, "bars", configuration.bars)
    validate_field(context, "annotations", configuration.annotations)
    validate_field(context, "annotations_font", configuration.annotations_font)
    validate_field(context, "sub_graphs", configuration.sub_graphs)

    if configuration.stacking !== nothing && configuration.sub_graphs.separate
        throw(ArgumentError("""
                            can't specify both $(location(context)).stacking
                            and $(location(context)).sub_graphs.separate
                            """))
    end

    if configuration.stacking !== nothing && configuration.value_axis.scale.log_base !== nothing
        throw(
            ArgumentError(
                "can't specify both $(location(context)).stacking and $(location(context)).value_axis.scale.log_base",
            ),
        )
    end

    return nothing
end

"""
    @kwdef mutable struct SeriesData <: AbstractPartData
        values::VectorValuesData = VectorValuesData()
        bars::VectorEntitiesData = VectorEntitiesData()
        name::Maybe{String} = nothing
        hover::Maybe{String} = nothing
        is_shown::Bool = true
        color::Maybe{String} = nothing
    end

One series of a [`SeriesBarsGraphData`](@ref). The `values` are required and numeric, one per bar; their title is the
value axis title shared by all the series. The `bars` hold the hovers and mask of the bars of this series alone. The
`name` is shown in the legend (or, with separate sub-graphs, as the title of the series' own axis; the names can't then
be combined with a title of the values). The `hover` (if any) is
prefixed to the hover of each bar of the series. A series which is not `is_shown` is left out of the graph. All the bars
of a series have the same `color`; a `nothing` means the color is chosen automatically by Plotly.
"""
@kwdef mutable struct SeriesData <: AbstractPartData
    values::VectorValuesData = VectorValuesData()
    bars::VectorEntitiesData = VectorEntitiesData()
    name::Maybe{String} = nothing
    hover::Maybe{String} = nothing
    is_shown::Bool = true
    color::Maybe{String} = nothing
end

function Common.visit_graph_parts(visitor::Function, part::SeriesData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, series::SeriesData)::Nothing
    validate_numeric_values(context, "values.vector", series.values.vector; is_required = true)

    values = series.values.vector
    @assert values !== nothing
    validate_vector_is_not_empty(context, "values.vector", values)
    n_bars = vector_length(values)

    validate_hover_lines_length(context, "bars", series.bars.hover_lines, "values.vector", n_bars)
    validate_vector_length(context, "bars.mask", series.bars.mask, "values.vector", n_bars)
    validate_entities_order(context, "bars", series.bars, "values.vector", n_bars; is_ordered = false)
    validate_in(context, "color") do
        validate_is_color(context, series.color)
        return nothing
    end

    return nothing
end

"""
    @kwdef mutable struct SeriesBarsGraphData <: AbstractGraphData
        figure_title::Maybe{String} = nothing
        series::Vector{SeriesData} = SeriesData[]
        order::Maybe{Vector{Int32}} = nothing
        bars::VectorEntitiesData = VectorEntitiesData()
        annotations::Vector{AnnotationData} = AnnotationData[]
        annotations_order::Maybe{Vector{Int32}} = nothing
    end

The data for a graph of multiple series of bars, a [`SeriesData`](@ref) per series.

All the series must have the same number of bars. The value axis title is the title of the series' values: all the
series that give one must give the same. The `bars` hold the names, hovers, mask and order shared by the bars of all
the series; their names are shown as the bar axis ticks, masked bars are left out of every series, and the order (if
any) is the order of the bars along the bar axis. The bars of each series may add hovers and a mask of their own, but
not an order, as they line up with the shared bars. When stacking, a series can't have a mask of its own, and with
`StackFractions` the (scaled) values must not be negative. At least one series must be `is_shown`. You can even add
annotations to the bars. They are shown in reading order: left to right, or top to bottom.

If `order` is specified, we draw the series in that order. Stacked, this is the order of the stack from its base; with
separate sub-graphs, this is the order of the series' own axes. The `order` describes all the series, including the ones
that are not `is_shown`; these are then left out, so hiding a series shifts the rest rather than leaving a gap.

The hover of a bar in a series is the `hover` of the series, then the shared hover of the bar, then the hover of the bar
in the series, skipping whichever is not specified.
"""
@kwdef mutable struct SeriesBarsGraphData <: AbstractGraphData
    figure_title::Maybe{String} = nothing
    series::Vector{SeriesData} = SeriesData[]
    order::Maybe{Vector{Int32}} = nothing
    bars::VectorEntitiesData = VectorEntitiesData()
    annotations::Vector{AnnotationData} = AnnotationData[]
    annotations_order::Maybe{Vector{Int32}} = nothing
end

function Common.visit_graph_parts(visitor::Function, part::SeriesBarsGraphData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, data::SeriesBarsGraphData)::Nothing
    validate_vector_is_not_empty(context, "series", data.series)

    validate_vector_entries(context, "series", data.series) do _, series
        validate(context, series)
        return nothing
    end

    first_values = data.series[1].values.vector
    @assert first_values !== nothing
    n_bars = vector_length(first_values)
    for (series_index, series) in enumerate(data.series)
        validate_vector_length(
            context,
            "series[$(series_index)].values.vector",
            series.values.vector,
            "series[1].values.vector",
            n_bars,
        )
    end

    validate_vector_length(context, "order", data.order, "series", length(data.series))
    validate_some_are_shown(context, "series", data.series)

    validate_vector_length(context, "bars.names", data.bars.names, "series[1].values.vector", n_bars)
    validate_hover_lines_length(context, "bars", data.bars.hover_lines, "series[1].values.vector", n_bars)
    validate_vector_length(context, "bars.mask", data.bars.mask, "series[1].values.vector", n_bars)
    validate_mask_is_not_empty(context, "bars.mask", data.bars.mask)
    for (series_index, series) in enumerate(data.series)
        if series.is_shown
            if data.bars.mask === nothing
                mask_field = "series[$(series_index)].bars.mask"
            else
                mask_field = "bars.mask & series[$(series_index)].bars.mask"
            end
            validate_mask_is_not_empty(context, mask_field, combined_mask(data.bars.mask, series.bars.mask))
        end
    end
    validate_entities_order(context, "bars", data.bars, "series[1].values.vector", n_bars; is_ordered = true)
    validate_vector_entries(context, "annotations", data.annotations) do _, annotation
        validate(context, annotation, "series[1].values.vector", n_bars, data.bars.mask)
        return nothing
    end
    validate_vector_length(
        context,
        "annotations_order",
        data.annotations_order,
        "annotations",
        length(data.annotations),
    )

    shared_values_title(context, "series", "values", VectorValuesData[series.values for series in data.series])

    return nothing
end

"""
A graph showing multiple series of bars. See [`SeriesBarsGraphData`](@ref) and [`SeriesBarsGraphConfiguration`](@ref).
"""
const SeriesBarsGraph = Graph{SeriesBarsGraphData, SeriesBarsGraphConfiguration}

"""
    function series_bars_graph(;
        [figure_title::Maybe{AbstractString} = nothing,
        series::AbstractVector{SeriesData} = SeriesData[],
        order::Maybe{AbstractVector{<:Integer}} = nothing,
        bars::VectorEntitiesData = VectorEntitiesData(),
        annotations::AbstractVector{AnnotationData} = AnnotationData[],
        annotations_order::Maybe{AbstractVector{<:Integer}} = nothing,
        configuration::SeriesBarsGraphConfiguration = SeriesBarsGraphConfiguration()]
    )::SeriesBarsGraph

Create a [`SeriesBarsGraph`](@ref) by initializing only the [`SeriesBarsGraphData`](@ref) fields (with an optional
[`SeriesBarsGraphConfiguration`](@ref)).
"""
function series_bars_graph(;
    figure_title::Maybe{AbstractString} = nothing,
    series::AbstractVector{SeriesData} = SeriesData[],
    order::Maybe{AbstractVector{<:Integer}} = nothing,
    bars::VectorEntitiesData = VectorEntitiesData(),
    annotations::AbstractVector{AnnotationData} = AnnotationData[],
    annotations_order::Maybe{AbstractVector{<:Integer}} = nothing,
    configuration::SeriesBarsGraphConfiguration = SeriesBarsGraphConfiguration(),
)::SeriesBarsGraph
    return SeriesBarsGraph(
        SeriesBarsGraphData(; figure_title, series, order, bars, annotations, annotations_order),
        configuration,
    )
end

function graph_values_orientation(graph::Union{BarsGraph, SeriesBarsGraph})::Maybe{ValuesOrientation}  # NOFLOSS
    return graph.configuration.values_orientation
end

# How the series of a graph are laid out: the indices of the series which are actually drawn, in the order they are
# drawn in, the value axis each of them is drawn on, and the total number of value axes.
struct SeriesArrangement
    series_indices::Vector{Int32}
    axis_indices::Vector{Int32}
    n_axes::Int
end

# Lay out the series of a graph: reorder them by the `order`, then leave out the ones that are not `is_shown`.
#
# Mirrored, the series are paired by adjacent positions in the order, and the pairing is what `is_shown` may not
# disturb; hiding one side leaves the other where it is, and a pair is left out only when neither of its sides is
# shown. Otherwise each shown series simply takes the next slot.
function series_arrangement(graph::SeriesBarsGraph)::SeriesArrangement
    series = graph.data.series
    ordered_indices = prefer_data(graph.data.order, 1:length(series))
    is_separate = graph.configuration.sub_graphs.separate

    series_indices = Int32[]
    axis_indices = Int32[]

    if !graph.configuration.mirrored
        for series_index in ordered_indices
            if series[series_index].is_shown
                push!(series_indices, series_index)
                push!(axis_indices, is_separate ? length(series_indices) : 1)
            end
        end
        n_axes = is_separate ? length(series_indices) : 1
    else
        n_pairs = 0
        for pair_position in 1:div(length(ordered_indices), 2)
            sides_indices = (ordered_indices[2 * pair_position - 1], ordered_indices[2 * pair_position])
            if !any(series[side_index].is_shown for side_index in sides_indices)
                continue
            end
            n_pairs += 1
            for (side, side_index) in enumerate(sides_indices)
                if series[side_index].is_shown
                    push!(series_indices, side_index)
                    push!(axis_indices, is_separate ? 2 * (n_pairs - 1) + side : side)
                end
            end
        end
        n_axes = is_separate ? 2 * n_pairs : 2
    end

    return SeriesArrangement(series_indices, axis_indices, n_axes)
end

# The value axis title shared by the series.
function series_value_axis_title(graph::SeriesBarsGraph)::Maybe{AbstractString}
    return shared_values_title(
        ValidationContext(["graph.data"]),
        "series",
        "values",
        VectorValuesData[series.values for series in graph.data.series],
    )
end

function Common.validate_graph(graph::SeriesBarsGraph)::Nothing
    n_series = length(graph.data.series)
    for (series_index, series) in enumerate(graph.data.series)
        values = numeric_values(series.values)
        values_context = ValidationContext(["graph.data.series", series_index, "values.vector"])
        validate_values(
            values_context,
            values,
            ValidationContext(["graph.configuration.value_axis"]),
            graph.configuration.value_axis,
        )

        if graph.configuration.stacking == StackFractions
            @assert values !== nothing
            for (bar_index, bar_value) in enumerate(values)
                scaled_value = scale_axis_value(graph.configuration.value_axis.scale, bar_value)
                if scaled_value === nothing || scaled_value < 0
                    throw(
                        ArgumentError(
                            "too low scaled $(location(values_context))[$(bar_index)]: $(scaled_value)\n" *
                            "is not at least: 0\n" *
                            "when using graph.configuration.stacking: StackFractions",
                        ),
                    )
                end
            end
        end

        # Stacking adds up the series bar by bar, so the bars of one series can't be masked on their own.
        if graph.configuration.stacking !== nothing && series.bars.mask !== nothing
            throw(
                ArgumentError(
                    "can't specify both graph.data.series[$(series_index)].bars.mask\n" *
                    "and graph.configuration.stacking",
                ),
            )
        end
    end

    arrangement = series_arrangement(graph)

    if series_value_axis_title(graph) !== nothing &&
       any(graph.data.series[series_index].name !== nothing for series_index in arrangement.series_indices) &&
       graph.configuration.sub_graphs.separate
        throw(
            ArgumentError(
                "can't specify both graph.data.series[*].values.title and graph.data.series[*].name\n" *
                "together with graph.configuration.sub_graphs.separate",
            ),
        )
    end

    if graph.configuration.mirrored && n_series % 2 != 0
        throw(
            ArgumentError("odd number of graph.data.series: $(n_series)\n" * "when using graph.configuration.mirrored"),
        )
    end

    return nothing
end

function data_overheads(graph::SeriesBarsGraph)::PixelsSpent
    # The annotations are stacked along the value axis, outside the data area unless they are the spine between the two
    # sides of a mirrored graph (see `data_gaps`).
    if is_annotations_spine(graph)
        overheads = Pair{String, Int}[]
    else
        overheads = sub_graphs_overheads(;
            n_annotations = length(displayed_annotations(graph.data.annotations, graph.data.annotations_order)),
            annotation_size = graph.configuration.annotations,
            extra_data_gap = annotations_extra_gap(graph),
        )
    end
    if graph.configuration.values_orientation == VerticalValues
        return PixelsSpent(Pair{String, Int}[], overheads)
    else
        return PixelsSpent(overheads, Pair{String, Int}[])
    end
end

function data_leading_overheads(graph::SeriesBarsGraph)::PixelSize
    # The annotations are at the start of the value axis: left of the bars if it is horizontal, else below them.
    if graph.configuration.values_orientation == VerticalValues
        return PixelSize(0, 0)
    else
        return PixelSize(sum(last, data_overheads(graph).width; init = 0), 0)
    end
end

# The number of positions of the bars of a `graph` along the bar axis: one per entry shown in at least one series.
function n_bar_positions(graph::SeriesBarsGraph)::Int
    first_values = graph.data.series[1].values.vector
    @assert first_values !== nothing
    n_entries = vector_length(first_values)
    is_shown_per_entry = fill(false, n_entries)
    for series in graph.data.series
        series_mask = combined_mask(graph.data.bars.mask, series.bars.mask)
        if series_mask === nothing
            return n_entries
        end
        is_shown_per_entry .|= series_mask
    end
    return count(is_shown_per_entry)
end

# The ranges of the scaled values of the value axes of a `graph` (see `implicit_value_ranges` of a bars graph). Each
# series covers its axis (and, mirrored, the axis facing it): its shown and hidden values, or stacked, the totals of the
# series of the axis. Stacked values also cover the values of the last series. Stacked fractions cover 0 to 1 (or 100%).
function implicit_value_ranges(
    graph::SeriesBarsGraph,
)::@NamedTuple{common::MaybeRange, specific::Maybe{Vector{MaybeRange}}}
    configuration = graph.configuration
    scale = configuration.value_axis.scale
    arrangement = series_arrangement(graph)
    n_axes = arrangement.n_axes
    shared_mask = graph.data.bars.mask
    shared_order = graph.data.bars.order
    specific = n_axes == 1 ? nothing : MaybeRange[MaybeRange() for _ in 1:n_axes]

    if configuration.stacking == StackFractions
        maximum_fraction = scale.percent ? 100 : 1
        common = MaybeRange(; minimum = 0, maximum = maximum_fraction)
        if specific !== nothing
            for axis_index in 1:n_axes
                specific[axis_index] = MaybeRange(; minimum = 0, maximum = maximum_fraction)
            end
        end

    else
        common = MaybeRange()
        total_scaled_values_per_axis = Maybe{AbstractVector{<:AbstractFloat}}[nothing for _ in 1:n_axes]
        all_total_scaled_values_per_axis = Maybe{AbstractVector{<:AbstractFloat}}[nothing for _ in 1:n_axes]
        last_scaled_values::AbstractVector{<:AbstractFloat} = Float32[]
        for (position, series_index) in enumerate(arrangement.series_indices)
            series = graph.data.series[series_index]
            series_mask = combined_mask(shared_mask, series.bars.mask)
            all_values = numeric_values(series.values)
            @assert all_values !== nothing
            scaled_values =
                scale_axis_values(scale, masked_values(all_values, series_mask, shared_order); clamp = false)
            @assert scaled_values !== nothing
            all_scaled_values = scale_axis_values(scale, all_values; clamp = false)
            axis_index = arrangement.axis_indices[position]

            if configuration.stacking === nothing
                collect_range!(common, scaled_values)
                collect_hidden_range!(common, scale, all_scaled_values, series_mask)
                if specific !== nothing
                    range_axes_indices =
                        configuration.mirrored ? (axis_index, mirror_value_axis_index(axis_index)) : (axis_index,)
                    for range_axis_index in range_axes_indices
                        collect_range!(specific[range_axis_index], scaled_values)
                        collect_hidden_range!(specific[range_axis_index], scale, all_scaled_values, series_mask)
                    end
                end
            else
                last_scaled_values = scaled_values
                total_scaled_values = total_scaled_values_per_axis[axis_index]
                all_total_scaled_values = all_total_scaled_values_per_axis[axis_index]
                if total_scaled_values === nothing
                    total_scaled_values_per_axis[axis_index] = copy(scaled_values)
                    all_total_scaled_values_per_axis[axis_index] = copy(all_scaled_values)
                else
                    @assert all_total_scaled_values !== nothing
                    total_scaled_values .+= scaled_values
                    all_total_scaled_values .+= all_scaled_values
                end
            end
        end

        if configuration.stacking == StackValues
            collect_range!(common, last_scaled_values)
            for (axis_index, total_scaled_values) in enumerate(total_scaled_values_per_axis)
                @assert total_scaled_values !== nothing
                all_total_scaled_values = all_total_scaled_values_per_axis[axis_index]
                @assert all_total_scaled_values !== nothing
                if specific === nothing
                    collect_range!(common, total_scaled_values)
                    collect_hidden_range!(common, scale, all_total_scaled_values, shared_mask)
                else
                    for range_axis_index in (axis_index, mirror_value_axis_index(axis_index))
                        collect_range!(specific[range_axis_index], total_scaled_values)
                        collect_hidden_range!(specific[range_axis_index], scale, all_total_scaled_values, shared_mask)
                    end
                end
            end
        else
            @assert configuration.stacking === nothing
        end
    end

    collect_zero_range!(common, configuration.value_axis, configuration.bar_axis)
    if specific !== nothing
        for specific_range in specific
            collect_zero_range!(specific_range, configuration.value_axis, configuration.bar_axis)
        end
    end
    return (; common, specific)
end

# The pixels between a tick label of the value axis and the annotations, at the least.
const TICK_LABEL_CLEARANCE = 2

# The pixels the annotations of a `graph` keep from its data, beyond their own gaps. They keep each annotation's label
# at least `TICK_LABEL_CLEARANCE` from the tick labels of the value axis. A straight label (horizontal or vertical)
# reaches toward the data. The tick labels reach back past the start of the data (see
# `tick_labels_reach_before_start`). Both reaches and the clearance must fit between the label's annotation and the
# data. A slanted label is parallel to the tick labels, so it may also sit beside them (see
# `slanted_tick_labels_overlap_shifts`). This is 0 without annotations, or when the graph is mirrored.
function annotations_extra_gap(graph::Union{BarsGraph, SeriesBarsGraph})::Int  # NOFLOSS
    annotations_data = displayed_annotations(graph.data.annotations, graph.data.annotations_order)
    if isempty(annotations_data) || (graph isa SeriesBarsGraph && graph.configuration.mirrored)
        return 0
    end
    ranges = implicit_value_ranges(graph)
    first_range = ranges.specific === nothing ? ranges.common : ranges.specific[1]
    value_axis = graph.configuration.value_axis
    scaled_range = final_scaled_range(first_range, value_axis)
    is_vertical_axis = graph.configuration.values_orientation == VerticalValues
    least_size = least_net_data_size(graph)
    least_length = is_vertical_axis ? least_size.height : least_size.width
    if ranges.specific !== nothing
        least_length /= length(ranges.specific)
    end

    annotations_font = graph.configuration.annotations_font
    font_size = annotations_font.size
    screen_angle = annotation_label_screen_angle(value_axis.ticks_angle, is_vertical_axis)
    is_straight = screen_angle in (-90, 0, 90)
    ticks_reach =
        is_straight ? tick_labels_reach_before_start(value_axis, scaled_range; is_vertical_axis, least_length) : 0.0
    annotation_size = graph.configuration.annotations
    n_annotations = length(annotations_data)
    extra_gap = 0.0
    overlap_shifts = NTuple{2, Float64}[]
    for (annotation_index, annotation_data) in enumerate(annotations_data)
        title = prefer_data(annotation_data.values.title, annotation_data.colors.title)
        if title !== nothing
            width = text_size(title, annotations_font).width
            # This is how far the data starts from the middle of the annotation, before any extra gap.
            stack_position =
                annotation_stack_position(; annotation_index, n_annotations, is_vertical = is_vertical_axis)
            distance =
                (n_annotations - stack_position + 1) * (annotation_size.size + annotation_size.gap) -
                annotation_size.size / 2
            if is_straight
                extent = rotated_label_extent(; width, height = font_size, screen_angle, is_vertical_axis)
                label_reach = is_vertical_axis ? extent.before : extent.after
                extra_gap = max(extra_gap, label_reach + ticks_reach + TICK_LABEL_CLEARANCE - distance)
            else
                anchor = is_vertical_axis ? (0.0, distance) : (-distance, 0.0)
                label_center =
                    anchor .+ slanted_annotation_label_center(; width, font_size, screen_angle, is_vertical_axis)
                append!(
                    overlap_shifts,
                    slanted_tick_labels_overlap_shifts(
                        value_axis,
                        scaled_range;
                        is_vertical_axis,
                        least_length,
                        label_center,
                        label_width = width,
                        clearance = TICK_LABEL_CLEARANCE,
                    ),
                )
            end
        end
    end

    # The least extra gap outside all the overlaps.
    for (low_shift, high_shift) in sort!(overlap_shifts)
        if low_shift < extra_gap < high_shift
            extra_gap = high_shift
        end
    end
    return ceil(Int, extra_gap)
end

# The screen angle of the label of an annotation. The label lines up with the tick labels of the value axis, which is
# vertical if `is_vertical_axis`. The label is rotated like these tick labels. If their `ticks_angle` isn't set, a label
# beside a vertical axis is horizontal. A label below a horizontal axis then stands up, so the labels of narrow
# annotations side by side don't overlap.
function annotation_label_screen_angle(ticks_angle::Maybe{Real}, is_vertical_axis::Bool)::Real
    if ticks_angle === nothing
        return is_vertical_axis ? 0 : -90
    else
        return axis_screen_ticks_angle(ticks_angle, is_vertical_axis)
    end
end

# The center of the label of an annotation, `width` pixels wide and `font_size` tall, drawn at a slanted `screen_angle`
# beside a value axis (vertical if `is_vertical_axis`). It is relative to the label's anchor, in screen pixels (x to
# the right, y down). Plotly rotates the label's box (with its padding), and places the bounding box of the result by
# the anchors `push_plotly_annotation!` gives it. The label is in the middle of this bounding box.
function slanted_annotation_label_center(;
    width::Real,
    font_size::Real,
    screen_angle::Real,
    is_vertical_axis::Bool,
)::NTuple{2, Float64}
    box_width = round(width + 2 * PLOTLY_ANNOTATION_PADDING)
    box_height = round(font_size + 2 * PLOTLY_ANNOTATION_PADDING)
    cosine = abs(cosd(screen_angle))
    sine = abs(sind(screen_angle))
    half_x_size = (box_width * cosine + box_height * sine) / 2
    half_y_size = (box_width * sine + box_height * cosine) / 2
    if is_vertical_axis
        return (-half_x_size, screen_angle < 0 ? half_y_size : -half_y_size)
    else
        return (screen_angle > 0 ? half_x_size : -half_x_size, half_y_size)
    end
end

# The pixels of the gaps between the bars of a `graph`, along the bar axis. Plotly puts half a gap on each side of each
# position.
function bars_gaps(graph::Union{BarsGraph, SeriesBarsGraph})::PixelsSpent  # NOFLOSS
    gap = graph.configuration.bars.gap
    n_positions = n_bar_positions(graph)
    if gap == 0 || n_positions == 0
        gaps = Pair{String, Int}[]
    else
        gaps = ["$(n_positions) gaps between bars of $(gap)" => n_positions * gap]
    end
    if graph.configuration.values_orientation == VerticalValues
        return PixelsSpent(gaps, Pair{String, Int}[])
    else
        return PixelsSpent(Pair{String, Int}[], gaps)
    end
end

# Whether the annotations of a series bars `graph` are the spine between the two sides of a mirrored graph (see
# `plotly_sub_graph_domain`), which is inside its data area.
function is_annotations_spine(graph::SeriesBarsGraph)::Bool
    return graph.configuration.mirrored &&
           series_arrangement(graph).n_axes == 2 &&
           !isempty(displayed_annotations(graph.data.annotations, graph.data.annotations_order))
end

function data_gaps(graph::SeriesBarsGraph)::PixelsSpent
    # The series are placed along the value axis, with the spine of annotations between the two sides of a mirrored
    # graph (see `is_annotations_spine`). The gaps between the bars are along the bar axis.
    gaps_between_bars = bars_gaps(graph)
    gaps = sub_graphs_gaps(;
        n_graphs = series_arrangement(graph).n_axes,
        graphs_gap = sub_graphs_gap(graph.configuration.sub_graphs),
        mirrored = graph.configuration.mirrored,
    )
    if is_annotations_spine(graph)
        append!(
            gaps,
            sub_graphs_overheads(;
                n_annotations = length(displayed_annotations(graph.data.annotations, graph.data.annotations_order)),
                annotation_size = graph.configuration.annotations,
            ),
        )
    end
    if graph.configuration.values_orientation == VerticalValues
        return PixelsSpent(gaps_between_bars.width, gaps)
    else
        return PixelsSpent(gaps, gaps_between_bars.height)
    end
end

function least_net_data_size(graph::SeriesBarsGraph)::PixelSize
    # Each separate sub-graph (a series, or a pair of series if mirrored) is at least the `minimal_size` along the value
    # axis, which the sub-graphs are placed along.
    minimal_net_data_size = graph.configuration.figure.minimal_net_data_size
    sub_graphs = graph.configuration.sub_graphs
    if !sub_graphs.separate
        return minimal_net_data_size
    end
    n_axes = series_arrangement(graph).n_axes
    n_sub_graphs = graph.configuration.mirrored ? div(n_axes, 2) : n_axes
    least_length = n_sub_graphs * sub_graphs.minimal_size
    if graph.configuration.values_orientation == VerticalValues
        return PixelSize(minimal_net_data_size.width, max(minimal_net_data_size.height, least_length))
    else
        return PixelSize(max(minimal_net_data_size.width, least_length), minimal_net_data_size.height)
    end
end

# The combination of the mask shared by all the series and the mask of one series (if any).
function combined_mask(
    shared_mask::Maybe{Union{AbstractVector{Bool}, BitVector}},
    series_mask::Maybe{Union{AbstractVector{Bool}, BitVector}},
)::Maybe{Union{AbstractVector{Bool}, BitVector}}
    if shared_mask === nothing
        return series_mask
    elseif series_mask === nothing
        return shared_mask
    else
        return map(&, shared_mask, series_mask)
    end
end

# Widen a range to include zero, which is where a bar is measured from, for a `ZeroPosition` of the `bar_axis`, so a bar
# graph whose values are all far from zero still shows their sizes rather than their differences. A log scale never
# reaches zero, so there a bar is measured from the smallest value shown.
function collect_zero_range!(
    scaled_range::MaybeRange,
    value_axis::AxisConfiguration,
    bar_axis::AxisConfiguration,
)::Nothing
    if bar_axis.position == ZeroPosition && value_axis.scale.log_base === nothing
        collect_range!(scaled_range, (0.0,))  # NOJET
    end
    return nothing
end

# The value axis of the other side of the same pair, which shows the same range so that both sides are drawn to the
# same scale.
function mirror_value_axis_index(value_axis_index::Integer)::Int
    return value_axis_index + (value_axis_index % 2 == 1 ? 1 : -1)
end

# The gap between the value axes. Mirrored, the two axes of a pair are adjacent whether or not the pairs are separate
# sub-graphs, so they are laid out with an explicit zero gap rather than with no gap at all - which would place them on
# top of each other.
function value_axes_gap(configuration::SeriesBarsGraphConfiguration)::Maybe{Real}
    gap = sub_graphs_gap(configuration.sub_graphs)
    if configuration.mirrored
        return gap === nothing ? 0.0 : gap
    else
        return gap
    end
end

function Common.graph_to_figure(graph::SeriesBarsGraph; kind::FigureKind = PlainFigure)::PlotlyFigure
    validate(ValidationContext(["graph"]), graph)

    traces = Vector{GenericTrace}()

    implicit_values_range, specific_scaled_ranges = implicit_value_ranges(graph)

    arrangement = series_arrangement(graph)
    series_indices = arrangement.series_indices
    n_series = length(series_indices)
    annotations_data = displayed_annotations(graph.data.annotations, graph.data.annotations_order)
    first_values = numeric_values(graph.data.series[1].values)
    @assert first_values !== nothing
    n_bars = vector_length(first_values)

    shared_mask = graph.data.bars.mask
    shared_order = graph.data.bars.order
    # Default names are given before masking so hidden bars do not shift the names of the rest.
    default_names = prefer_data(graph.data.bars.names, string.(1:n_bars))

    n_axes = arrangement.n_axes

    # Stacked fractions divide each series by the totals of its axis.
    total_scaled_values_per_axis = Maybe{AbstractVector{<:AbstractFloat}}[nothing for _ in 1:n_axes]
    specific_scaled_values = Vector{AbstractVector{<:Real}}(undef, n_series)

    show_in_legend =
        any(graph.data.series[series_index].name !== nothing for series_index in series_indices) &&
        !graph.configuration.sub_graphs.separate
    has_hovers = false

    for (position, series_index) in enumerate(series_indices)
        series = graph.data.series[series_index]
        series_mask = combined_mask(shared_mask, series.bars.mask)
        all_values = numeric_values(series.values)
        @assert all_values !== nothing
        values = masked_values(all_values, series_mask, shared_order)

        bar_axis_title = graph.configuration.bar_axis.title
        series_hover = series.hover
        hovers = joined_hovers(
            series_hover === nothing ? nothing : fill(series_hover, length(values)),
            masked_values(entities_hovers(graph.data.bars; names_title = bar_axis_title), series_mask, shared_order),
            masked_values(entities_hovers(series.bars; names_title = bar_axis_title), series_mask, shared_order),
        )
        has_hovers |= hovers !== nothing

        scaled_values = push_bar_trace!(;
            traces,
            uid = trace_uid("Series", series_index, nothing),
            sub_graph = SubGraph(;
                index = arrangement.axis_indices[position],
                n_graphs = n_axes,
                graphs_gap = value_axes_gap(graph.configuration),
                mirrored = graph.configuration.mirrored,
                n_annotations = length(annotations_data),
                annotation_size = graph.configuration.annotations,
            ),
            name = series.name,
            values,
            value_axis = graph.configuration.value_axis,
            values_orientation = graph.configuration.values_orientation,
            color = series.color,
            hovers,
            show_in_legend,
            names = masked_values(default_names, series_mask, shared_order),
        )

        specific_scaled_values[position] = scaled_values
        axis_index = arrangement.axis_indices[position]

        if graph.configuration.stacking == StackFractions
            total_scaled_values = total_scaled_values_per_axis[axis_index]
            if total_scaled_values === nothing
                total_scaled_values_per_axis[axis_index] = copy(scaled_values)
            else
                total_scaled_values .+= scaled_values
            end
        end
    end

    if graph.configuration.stacking == StackFractions
        for total_scaled_values in total_scaled_values_per_axis
            @assert total_scaled_values !== nothing
            total_scaled_values[total_scaled_values .== 0] .= 1
        end

        for position in 1:n_series
            specific_scaled_values[position] ./= total_scaled_values_per_axis[arrangement.axis_indices[position]]
            if graph.configuration.value_axis.scale.percent
                specific_scaled_values[position] .*= 100
            end
        end
    end

    next_colors_scale_index = [1]
    has_legend_only_traces = [false]
    annotations_colors = push_annotations_traces!(;
        traces,
        role = "Annotation",
        names = default_names,
        show_grid = graph.configuration.value_axis.show_grid,
        values_orientation = graph.configuration.values_orientation,
        n_graphs = n_axes,
        graphs_gap = value_axes_gap(graph.configuration),
        mirrored = graph.configuration.mirrored,
        next_colors_scale_index,
        has_legend_only_traces,
        next_legend_index = [Int(show_in_legend)],
        annotations_data,
        annotation_size = graph.configuration.annotations,
        entries_hovers = entities_hovers(graph.data.bars; names_title = graph.configuration.bar_axis.title),
        mask = shared_mask,
        order = masked_values(collect(1:n_bars), shared_mask, shared_order),
    )

    series_legend_labels = if show_in_legend
        String[
            name for
            name in (graph.data.series[series_index].name for series_index in series_indices) if name !== nothing
        ]
    else
        String[]
    end
    # Each pass of the layout records its own pixel patches; the last pass is the final one.
    final_pixel_patches = Ref{Maybe{PixelPatches}}(nothing)

    # Rebound, so the closure doesn't box them.
    layout =
        let has_hovers = has_hovers,
            implicit_values_range = implicit_values_range,
            specific_scaled_ranges = specific_scaled_ranges

            finalize_layout(graph) do graph, plot_size
                final_pixel_patches[] = kind === ScriptedFigure ? PixelPatches() : nothing
                return bars_layout(;
                    graph,
                    has_tick_names = graph.data.bars.names !== nothing,
                    series_legend_labels,
                    has_hovers,
                    implicit_values_range,
                    specific_scaled_ranges,
                    annotations_colors,
                    has_legend_only_traces,
                    plot_size,
                    pixel_patches = final_pixel_patches[],
                )
            end
        end
    set_layout_pixel_patches!(layout, final_pixel_patches[])
    set_layout_ui_revision!(layout, graph, kind)

    return plotly_figure(traces, layout)
end

# Plotly grows a bar from zero, which is the scaled value of 1 on a `Log2Base` axis. A base far below any scaled value
# grows it from the bottom of the axis instead. Plotly still hovers the value (the base plus the length of the bar).
const FAR_BARS_BASE = -1.0e6

# The color of the bars: a single color, or a color value per bar.
const BarsColor = Union{AbstractVector{<:Union{Real, Missing}}, AbstractVector{<:AbstractString}, AbstractString}

# Push the trace of some bars, with the `uid` (see `trace_uid`). Return the scaled values of the trace. They are a copy,
# which the caller may change (e.g. into stacked fractions).
function push_bar_trace!(;
    traces::Vector{GenericTrace},
    uid::AbstractString,
    values::AbstractVector{<:Real},
    value_axis::AxisConfiguration,
    basis_sub_graph::Maybe{SubGraph} = nothing,
    values_orientation::ValuesOrientation,
    color::Maybe{BarsColor} = nothing,
    hovers::Maybe{AbstractVector{<:AbstractString}} = nothing,
    names::Maybe{AbstractVector{<:AbstractString}} = nothing,
    positions::Maybe{AbstractVector{<:Real}} = nothing,
    name::Maybe{AbstractString} = nothing,
    sub_graph::SubGraph,
    show_in_legend::Bool = false,
    colors_scale_index::Maybe{Integer} = nothing,
)::AbstractVector{<:AbstractFloat}
    xaxis_index, x0, yaxis_index, y0 =
        plotly_sub_graph_axes(; basis_sub_graph, values_sub_graph = sub_graph, values_orientation)

    scaled_values = scale_axis_values(value_axis.scale, values; clamp = false, copy = true)

    # The bars are placed at the given numeric `positions` (e.g. the entries of a heatmap with gaps), else by their
    # names.
    if positions !== nothing
        bar_positions = positions
    elseif names !== nothing
        bar_positions = names
    else
        bar_positions = String[string(index) for index in 1:length(scaled_values)]
    end

    plotly_values = plotly_axis_values(value_axis.scale, scaled_values; is_plotly_log = true)
    if value_axis.scale.log_base === Log2Base
        base = FAR_BARS_BASE
        plotly_values = plotly_values .- base
    else
        base = nothing
    end

    if values_orientation == VerticalValues
        xs = bar_positions
        ys = plotly_values
        orientation = "v"
    elseif values_orientation == HorizontalValues
        xs = plotly_values
        ys = bar_positions
        orientation = "h"
    else
        @assert false
    end

    push!(
        traces,
        Core.invokelatest(
            bar;
            x = xs,
            y = ys,
            x0,
            y0,
            base,
            xaxis = plotly_axis("x", xaxis_index; short = true),
            yaxis = plotly_axis("y", yaxis_index; short = true),
            name,
            # At given positions, each bar is an entry 1 unit wide; Plotly would widen bars which have gaps between
            # them.
            width = positions === nothing ? nothing : 1,
            orientation = orientation,
            marker_color = color,
            marker_coloraxis = plotly_axis("color", colors_scale_index),
            customdata = hovers,
            hovertemplate = hovers === nothing ? nothing : "%{customdata}<extra></extra>",
            hoverinfo = hovers === nothing ? "none" : nothing,
            showlegend = show_in_legend,
            uid,
        )::GenericTrace{Dict{Symbol, Any}},
    )

    return scaled_values
end

# Push the traces of the annotations. Their `uid`s are of the `role` (e.g. `"Annotation"`) and the annotation's index.
function push_annotations_traces!(;
    traces::Vector{GenericTrace},
    role::AbstractString,
    names::Maybe{AbstractVector{<:AbstractString}},
    show_grid::Bool,
    basis_sub_graph::Maybe{SubGraph} = nothing,
    values_orientation::ValuesOrientation,
    n_graphs::Integer = 1,
    graphs_gap::Maybe{Real} = nothing,
    mirrored::Bool = false,
    next_colors_scale_index::AbstractVector{<:Integer},
    has_legend_only_traces::AbstractVector{Bool},
    next_legend_index::AbstractVector{<:Integer},
    annotations_data::AbstractVector{AnnotationData},
    annotation_size::AnnotationSize,
    entries_hovers::Maybe{AbstractVector{<:AbstractString}},
    mask::Maybe{Union{BitVector, AbstractVector{Bool}}} = nothing,
    order::Maybe{AbstractVector{<:Integer}} = nothing,
    position_per_entry::Maybe{AbstractVector{<:Real}} = nothing,
)::AbstractVector{ConfiguredColors}
    return ConfiguredColors[
        push_annotation_traces!(;
            traces,
            role,
            names,
            show_grid,
            basis_sub_graph,
            values_orientation,
            n_graphs,
            graphs_gap,
            mirrored,
            annotation_index,
            n_annotations = length(annotations_data),
            annotation_data,
            annotation_size,
            entries_hovers,
            next_colors_scale_index,
            has_legend_only_traces,
            next_legend_index,
            mask,
            order,
            position_per_entry,
        ) for (annotation_index, annotation_data) in enumerate(annotations_data)
    ]
end

# Push the traces of one annotation. The annotation values, `entries_hovers` and `names` cover all the entries; the
# `order` (if any) selects the shown entries, in the order they are shown in, and the `mask` (if any) marks them. The
# `uid` of its bars is of the `role` and the `annotation_index`, and of each of its legend-only traces also of the
# value.
function push_annotation_traces!(;
    traces::Vector{GenericTrace},
    role::AbstractString,
    names::Maybe{AbstractVector{<:AbstractString}},
    show_grid::Bool,
    basis_sub_graph::Maybe{SubGraph},
    values_orientation::ValuesOrientation,
    n_graphs::Integer,
    graphs_gap::Maybe{Real},
    mirrored::Bool,
    annotation_index::Integer,
    n_annotations::Integer,
    annotation_data::AnnotationData,
    annotation_size::AnnotationSize,
    entries_hovers::Maybe{AbstractVector{<:AbstractString}},
    next_colors_scale_index::AbstractVector{<:Integer},
    has_legend_only_traces::AbstractVector{Bool},
    next_legend_index::AbstractVector{<:Integer},
    mask::Maybe{Union{BitVector, AbstractVector{Bool}}},
    order::Maybe{AbstractVector{<:Integer}},
    position_per_entry::Maybe{AbstractVector{<:Real}},
)::ConfiguredColors
    annotation_title = prefer_data(annotation_data.values.title, annotation_data.colors.title)
    annotation_values = annotation_data.values.vector
    @assert annotation_values !== nothing

    colors = configured_colors(;
        colors_configuration = annotation_data.colors,
        colors_title = annotation_title,
        colors_values = annotation_values,
        next_colors_scale_index,
        mask,
    )

    sub_graph = SubGraph(;
        index = -annotation_index,
        n_graphs,
        graphs_gap,
        mirrored,
        n_annotations,
        annotation_size,
        is_vertical = values_orientation == VerticalValues,
    )

    # Each categorical annotation is a Plotly legend of its own, with an entry per category of the shown entries except
    # the empty one, in the order of the palette. It is shown only if it has an entry.
    final_categorical_palette = colors.final_categorical_palette
    if colors.show_in_legend && final_categorical_palette !== nothing
        palette_dict = categorical_colors_dict(final_categorical_palette)
        @assert order !== nothing
        shown_categories = Core.invokelatest(shown_annotation_categories, annotation_values, order)::Set{String}
        colors.legend_labels = String[String(name) for name in keys(palette_dict) if name in shown_categories]
        colors.show_in_legend = !isempty(colors.legend_labels)
        if colors.show_in_legend
            next_legend_index[1] += 1
            legend = plotly_legend(next_legend_index[1])
            has_legend_only_traces[1] = true
            for label in colors.legend_labels
                push_annotation_legend_trace!(;
                    traces,
                    color = palette_dict[label],
                    value = label,
                    legend,
                    uid = trace_uid("$(role) legend", annotation_index, label),
                )
            end
        end
    end

    final_colors_values = colors.final_colors_values
    @assert final_colors_values isa AbstractVector

    push_bar_trace!(;
        traces,
        uid = trace_uid(role, annotation_index, nothing),
        sub_graph,
        values = fill(1.0f0, order === nothing ? length(annotation_values) : length(order)),
        value_axis = AxisConfiguration(;
            scale = ScaleConfiguration(; minimum = 0, maximum = 1),
            show_ticks = false,
            show_grid,
        ),
        basis_sub_graph,
        values_orientation,
        color = order === nothing ? final_colors_values : masked_values(final_colors_values, nothing, order),
        hovers = if entries_hovers === nothing || order === nothing
            entries_hovers
        else
            masked_values(entries_hovers, nothing, order)
        end,
        names = names === nothing || order === nothing ? names : masked_values(names, nothing, order),
        positions = position_per_entry,
        name = annotation_title,
        show_in_legend = false,
        colors_scale_index = colors.colors_scale_index,
    )

    return colors
end

# The categories of the shown entries of an annotation (those the `order` selects), except the empty one. The `values`
# are an abstractly typed field, so this is a function barrier for them.
function shown_annotation_categories(
    values::AbstractVector{<:AbstractString},
    order::AbstractVector{<:Integer},
)::Set{String}
    categories = Set{String}()
    for index in order
        if !isempty(values[index])
            push!(categories, String(values[index]))
        end
    end
    return categories
end

# Push a legend-only trace for a `value` of a categorical annotation, in its `color`, with the `uid`.
function push_annotation_legend_trace!(;
    traces::Vector{GenericTrace},
    color::AbstractString,
    value::AbstractString,
    legend::AbstractString,
    uid::AbstractString,
)::Nothing
    push!(
        traces,
        Core.invokelatest(
            bar;
            x = [0],
            y = [0],
            x0 = 0,
            y0 = 0,
            xaxis = "x99",
            yaxis = "y99",
            name = value,
            marker_color = color,
            legend,
            showlegend = true,
            hoverinfo = "skip",
            uid,
        )::GenericTrace{Dict{Symbol, Any}},
    )

    return nothing
end

# The title of the value axis given in the graph data. The bar axis is titled by the configuration alone, since its
# names are entities rather than values and carry no title of their own.
function data_value_axis_title(graph::BarsGraph)::Maybe{AbstractString}
    return graph.data.values.title
end

function data_value_axis_title(graph::SeriesBarsGraph)::Maybe{AbstractString}
    return series_value_axis_title(graph)
end

function bars_layout(;  # NOFLOSS
    graph::Union{BarsGraph, SeriesBarsGraph},
    has_tick_names::Bool,
    series_legend_labels::AbstractVector{<:AbstractString},
    has_hovers::Bool = false,
    implicit_values_range::MaybeRange,
    specific_scaled_ranges::Maybe{AbstractVector{MaybeRange}} = nothing,
    colors::Maybe{ConfiguredColors} = nothing,
    annotations_colors::AbstractVector{ConfiguredColors},
    has_legend_only_traces::AbstractVector{Bool},
    plot_size::GenericSize{Float32},
    pixel_patches::Maybe{PixelPatches} = nothing,
)::Layout
    scaled_values_range = final_scaled_range(implicit_values_range, graph.configuration.value_axis)
    # The sub-graphs and annotations are placed along the value axis.
    pixel_length = graph.configuration.values_orientation == VerticalValues ? plot_size.height : plot_size.width

    if specific_scaled_ranges !== nothing
        specific_scaled_ranges = Range[
            final_scaled_range(specific_scaled_range, graph.configuration.value_axis) for
            specific_scaled_range in specific_scaled_ranges
        ]
    end

    shapes = Shape[]
    n_annotations = length(annotations_colors)

    # The value axis comes after the axes of the annotations.
    if graph isa BarsGraph
        if graph.configuration.values_orientation == VerticalValues
            push_horizontal_bands_shapes(
                shapes,
                graph.configuration.value_axis,
                scaled_values_range,
                graph.data.value_bands,
                graph.configuration.value_bands;
                values_ref = plotly_axis("y", 1 + n_annotations; short = true, force = true),
                is_plotly_log = true,
            )
        else
            push_vertical_bands_shapes(
                shapes,
                graph.configuration.value_axis,
                scaled_values_range,
                graph.data.value_bands,
                graph.configuration.value_bands;
                values_ref = plotly_axis("x", 1 + n_annotations; short = true, force = true),
                is_plotly_log = true,
            )
        end
    end

    # The side panel holds the legend of the series (if any), then one legend per categorical annotation (in the order
    # their traces were pushed), then the color scales.
    figure_configuration = graph.configuration.figure
    annotations_data = displayed_annotations(graph.data.annotations, graph.data.annotations_order)
    # Each legend is its title, its labels, its configuration, and whether its entries are traces of data (the series)
    # rather than symbols (the colors of an annotation).
    legends = Tuple{Maybe{AbstractString}, Vector{String}, Maybe{LegendConfiguration}, Bool}[]
    if !isempty(series_legend_labels)
        push!(legends, (nothing, collect(series_legend_labels), nothing, true))
    end
    for (annotation_colors, annotation_data) in zip(annotations_colors, annotations_data)
        if annotation_colors.show_in_legend && annotation_colors.final_categorical_palette !== nothing
            push!(
                legends,
                (
                    prefer_data(annotation_data.values.title, annotation_data.colors.title),
                    annotation_colors.legend_labels,
                    annotation_data.colors.legend,
                    false,
                ),
            )
        end
    end

    sides_content = SidesContent(graph; plot_size)
    layout = plotly_layout(
        figure_configuration;
        sides_content,
        title = graph.data.figure_title,
        has_legend = !isempty(legends),
        has_hovers,
        shapes,
    )

    value_axis_title = data_value_axis_title(graph)
    bar_axis = graph.configuration.bar_axis

    if graph isa SeriesBarsGraph
        if graph.configuration.stacking == StackValues
            layout["barmode"] = "stack"
        elseif graph.configuration.stacking == StackFractions
            layout["barmode"] = "relative"
        else
            @assert graph.configuration.stacking === nothing
        end
        arrangement = series_arrangement(graph)
        # The series which titles each value axis, if any; mirrored, the hidden side of a shown pair has none.
        series_index_per_axis = Maybe{Int}[nothing for _ in 1:(arrangement.n_axes)]
        for (position, series_index) in enumerate(arrangement.series_indices)
            series_index_per_axis[arrangement.axis_indices[position]] = series_index
        end
        n_series = length(arrangement.series_indices)
        graphs_gap = value_axes_gap(graph.configuration)
        n_graphs = arrangement.n_axes
        mirrored = graph.configuration.mirrored
    else
        series_index_per_axis = nothing
        n_series = 1
        graphs_gap = nothing
        n_graphs = 1
        mirrored = false
    end

    if graph.configuration.values_orientation == VerticalValues
        value_axis_letter = "y"
        bar_axis_letter = "x"
    elseif graph.configuration.values_orientation == HorizontalValues
        value_axis_letter = "x"
        bar_axis_letter = "y"
    else
        @assert false
    end

    # Plotly's gap is a fraction of each position of the bars, whose number divides the bar axis.
    bars_gap_rate = graph.configuration.bars.gap * n_bar_positions(graph)
    layout["bargap"] = bars_gap_rate / (bar_axis_letter == "x" ? plot_size.width : plot_size.height)
    if pixel_patches !== nothing && bars_gap_rate > 0
        scalar = bar_axis_letter == "x" ? "width" : "height"
        add_pixel_scalar!(pixel_patches, scalar; axis = bar_axis_letter)
        add_pixel_patch!(pixel_patches; path = "bargap", scalar, base = 0, rate = bars_gap_rate)
    end

    annotation_size = graph.configuration.annotations
    extra_data_gap = annotations_extra_gap(graph)

    if specific_scaled_ranges === nothing
        axis_index = 1 + n_annotations
        sub_graph = SubGraph(;
            index = 1,
            n_graphs,
            graphs_gap,
            mirrored,
            n_annotations,
            annotation_size,
            extra_data_gap,
            pixel_length,
        )
        set_layout_axis!(
            layout,
            plotly_axis(value_axis_letter, axis_index),
            graph.configuration.value_axis;
            sides_content,
            title = prefer_data(value_axis_title, graph.configuration.value_axis.title),
            range = scaled_values_range,
            domain = plotly_sub_graph_domain(sub_graph),
            is_plotly_log = true,
        )
        add_sub_graph_domain_pixel_patch!(pixel_patches; axis = plotly_axis(value_axis_letter, axis_index), sub_graph)
    else
        @assert graph isa SeriesBarsGraph
        for value_axis_position in 1:n_graphs
            axis_index = value_axis_position + n_annotations
            # Only an axis of its own can be titled by a series; when the pairs share their axes, the series are named
            # in the legend instead.
            if !graph.configuration.sub_graphs.separate
                title = prefer_data(value_axis_title, graph.configuration.value_axis.title)
            else
                @assert series_index_per_axis !== nothing
                series_index = series_index_per_axis[value_axis_position]
                title = prefer_data(
                    series_index === nothing ? nothing : graph.data.series[series_index].name,
                    prefer_data(value_axis_title, graph.configuration.value_axis.title),
                )
            end
            sub_graph = SubGraph(;
                index = value_axis_position,
                n_graphs,
                graphs_gap,
                mirrored,
                n_annotations,
                annotation_size,
                extra_data_gap,
                pixel_length,
            )
            set_layout_axis!(
                layout,
                plotly_axis(value_axis_letter, axis_index),
                graph.configuration.value_axis;
                sides_content,
                title,
                range = specific_scaled_ranges[value_axis_position],
                domain = plotly_sub_graph_domain(sub_graph),
                # Mirrored, the 1st axis of each pair grows away from the shared bar axis, which is to its right.
                is_reversed = mirrored && value_axis_position % 2 == 1,
                is_plotly_log = true,
            )
            add_sub_graph_domain_pixel_patch!(
                pixel_patches;
                axis = plotly_axis(value_axis_letter, axis_index),
                sub_graph,
            )
        end
    end

    # The line of a `ZeroPosition` of the bar axis is Plotly's zero line of each value axis, at the zero of every
    # sub-graph. Where 0 can't be shown, it is the bar axis' own line at the plot's edge, as for a `MinimumPosition`.
    zero = scaled_zero(graph.configuration.value_axis.scale)
    is_zero_shown = zero !== nothing && scaled_values_range.minimum <= zero <= scaled_values_range.maximum
    if bar_axis.position == ZeroPosition && is_zero_shown
        for value_axis_position in 1:n_graphs
            axis = plotly_axis(value_axis_letter, value_axis_position + n_annotations)
            @assert axis !== nothing
            layout[axis][:zeroline] = true
        end
    end
    is_edge_line = bar_axis.position == MinimumPosition || (bar_axis.position == ZeroPosition && !is_zero_shown)

    # The names of the bars belong outside everything, beyond the annotations (see `annotations_names_anchor`). A
    # mirrored pair puts its annotations in the spine, so there the names are anchored to the 1st of the two sides.
    if mirrored && n_graphs == 2 && n_annotations > 0
        bar_axis_anchor = plotly_axis(value_axis_letter, 1 + n_annotations; short = true, force = true)
    else
        bar_axis_anchor = annotations_names_anchor(;
            axis_letter = value_axis_letter,
            n_annotations,
            is_vertical = value_axis_letter == "y",
        )
    end

    show_tick_names = has_tick_names && bar_axis.show_ticks
    is_vertical_bar_axis = bar_axis_letter == "y"
    bar_axis_screen_ticks_angle = axis_screen_ticks_angle(bar_axis.ticks_angle, is_vertical_bar_axis)

    bar_axis_title = plotly_title(bar_axis.title)
    if bar_axis_title !== nothing
        bar_axis_title[:standoff] = AXIS_TITLE_STANDOFF
        bar_axis_title[:font] = plotly_font(bar_axis.title_font)
    end
    layout["$(bar_axis_letter)axis"] = Dict{Symbol, Any}(
        :showgrid => false,
        :showticklabels => show_tick_names,
        :tickangle => (show_tick_names && bar_axis_screen_ticks_angle != 0) ? bar_axis_screen_ticks_angle : nothing,
        :tickfont => show_tick_names ? plotly_font(bar_axis.ticks_font) : nothing,
        :title => bar_axis_title,
        :automargin => true,
        :anchor => bar_axis_anchor,
        :showline => is_edge_line ? true : nothing,
    )

    # The bars may be in any order, so each place may hold the widest name.
    bars_names = graph.data.bars.names
    if show_tick_names && bars_names !== nothing
        n_bars = length(bars_names)
        font_size = bar_axis.ticks_font.size
        widest = maximum(text_size(name, bar_axis.ticks_font).width for name in bars_names; init = 0.0)
        labels_widths = fill(Float32(widest), n_bars)
        labels_positions = Float32.(((1:n_bars) .- 0.5) ./ n_bars)
        labels_height = font_size
        labels_gap = tick_labels_gap(; font_size, is_vertical_axis = is_vertical_bar_axis)
    else
        labels_widths = labels_positions = Float32[]
        labels_height = labels_gap = 0
    end
    add_labels!(
        sides_content;
        widths = labels_widths,
        positions = labels_positions,
        height = labels_height,
        screen_angle = bar_axis_screen_ticks_angle,
        is_vertical_axis = is_vertical_bar_axis,
        gap = labels_gap,
        title_height = if bar_axis.title === nothing
            0
        else
            text_size(bar_axis.title::AbstractString, bar_axis.title_font).height
        end,
        standoff = AXIS_TITLE_STANDOFF,
    )

    layout["annotations"] = plotly_annotations = []
    for (annotation_index, annotation_data) in enumerate(annotations_data)
        sub_graph = SubGraph(;
            index = -annotation_index,
            n_graphs,
            graphs_gap,
            mirrored,
            n_annotations,
            annotation_size,
            is_vertical = graph.configuration.values_orientation == VerticalValues,
            pixel_length,
        )
        push_plotly_annotation!(;
            plotly_annotations,
            values_sub_graph = sub_graph,
            values_orientation = graph.configuration.values_orientation,
            title = prefer_data(annotation_data.values.title, annotation_data.colors.title),
            ticks_angle = graph.configuration.value_axis.ticks_angle,
            font = graph.configuration.annotations_font,
            sides_content,
        )
        set_layout_axis!(
            layout,
            plotly_axis(value_axis_letter, annotation_index),
            graph.configuration.value_axis;
            sides_content,
            range = Range(; minimum = 0, maximum = 1),
            domain = plotly_sub_graph_domain(sub_graph),
            is_tick_axis = false,
            is_fixed_range = true,
        )
        add_sub_graph_domain_pixel_patch!(
            pixel_patches;
            axis = plotly_axis(value_axis_letter, annotation_index),
            sub_graph,
        )
    end

    side_panel_items = SidePanelItem[]
    for (legend_index, (legend_title, legend_labels, legend_configuration, is_data_legend)) in enumerate(legends)
        set_layout_legend!(layout, legend_index; title = legend_title, is_data_legend)
        append!(
            side_panel_items,
            legend_side_panel_items(;
                legend = plotly_legend(legend_index),
                labels = legend_labels,
                title = legend_title,
                legend_configuration,
                default_order = CATEGORICAL_LEGEND_ORDER,
                sides_content,
            ),
        )
    end

    if colors !== nothing && colors.colors_scale_index !== nothing
        set_layout_colorscale!(;
            layout,
            colors_scale_index = colors.colors_scale_index,
            colors_configuration = colors.colors_configuration,
            scaled_colors_palette = colors.scaled_colors_palette,
            range = colors.final_colors_range,
            title = colors.colors_title,
            show_scale = colors.show_scale,
            side_panel_items,
            sides_content,
        )
    end

    for (annotation_colors, annotation_data) in zip(annotations_colors, annotations_data)
        if annotation_colors.colors_scale_index !== nothing
            set_layout_colorscale!(;
                layout,
                colors_scale_index = annotation_colors.colors_scale_index,
                colors_configuration = annotation_data.colors,
                scaled_colors_palette = annotation_colors.scaled_colors_palette,
                range = annotation_colors.final_colors_range,
                title = prefer_data(annotation_data.values.title, annotation_data.colors.title),
                show_scale = annotation_colors.show_scale,
                side_panel_items,
                sides_content,
            )
        end
    end

    if has_legend_only_traces[1]
        layout["xaxis99"] =
            Dict(:domain => [0, 0.001], :showgrid => false, :showticklabels => false, :fixedrange => true)
        layout["yaxis99"] =
            Dict(:domain => [0, 0.001], :showgrid => false, :showticklabels => false, :fixedrange => true)
    end

    place_side_panel!(layout, figure_configuration, side_panel_items; sides_content, pixel_patches)
    set_layout_margins!(layout, figure_configuration, sides_content)
    return layout
end

function push_plotly_annotation!(;
    plotly_annotations::AbstractVector,
    basis_sub_graph::Maybe{SubGraph} = nothing,
    values_sub_graph::Maybe{SubGraph} = nothing,
    values_orientation::ValuesOrientation,
    title::Maybe{AbstractString},
    ticks_angle::Maybe{Real},
    font::FontConfiguration,
    sides_content::SidesContent,
)::Nothing
    if title !== nothing
        xaxis_index, _, yaxis_index, _ = plotly_sub_graph_axes(; values_sub_graph, basis_sub_graph, values_orientation)
        # The label lines up with the tick labels of the vertical axis (left of a horizontal annotation) or of the
        # horizontal axis (below a vertical annotation), so it is rotated and anchored like them.
        is_vertical_axis = values_orientation == VerticalValues
        screen_angle = annotation_label_screen_angle(ticks_angle, is_vertical_axis)
        textangle = screen_angle != 0 ? screen_angle : nothing
        # The label is at the middle of its annotation, along the values axis.
        domain = something(values_sub_graph === nothing ? nothing : plotly_sub_graph_domain(values_sub_graph), [0, 1])
        add_labels!(
            sides_content;
            widths = [text_size(title, font).width],
            positions = [(domain[1] + domain[2]) / 2],
            height = font.size,
            screen_angle,
            is_vertical_axis,
            gap = PLOTLY_ANNOTATION_PADDING,
        )
        if is_vertical_axis
            x = 0
            y = 0.5
            xanchor = "right"
            yanchor = slanted_label_anchor(
                screen_angle;
                negative_anchor = "top",
                positive_anchor = "bottom",
                straight_anchor = "middle",
            )
        else
            x = 0.5
            y = 0
            xanchor = slanted_label_anchor(
                screen_angle;
                negative_anchor = "right",
                positive_anchor = "left",
                straight_anchor = "center",
            )
            yanchor = "top"
        end
        push!(
            plotly_annotations,
            Dict{Symbol, Any}(
                :text => title,
                :font => plotly_font(font),
                :textangle => textangle,
                :x => x,
                :y => y,
                :xanchor => xanchor,
                :yanchor => yanchor,
                :xref => "$(plotly_axis("x", xaxis_index; short = true, force = true)) domain",
                :yref => "$(plotly_axis("y", yaxis_index; short = true, force = true)) domain",
                :showarrow => false,
            ),
        )
        return nothing
    end
end

# The anchor of a label at the `screen_angle` (clockwise): the `negative_anchor` for a label whose line rises to the
# right (e.g. -45), the `positive_anchor` for one which falls to the right (e.g. 45), and the `straight_anchor` for a
# horizontal or vertical one.
function slanted_label_anchor(
    screen_angle::Real;
    negative_anchor::AbstractString,
    positive_anchor::AbstractString,
    straight_anchor::AbstractString,
)::AbstractString
    @assert -90 <= screen_angle <= 90
    if -90 < screen_angle < 0
        return negative_anchor
    elseif 0 < screen_angle < 90
        return positive_anchor
    else
        return straight_anchor
    end
end

end
