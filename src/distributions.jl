"""
Graphs for showing probability distributions.
"""
module Distributions

export BoxDistribution
export BoxOutliersDistribution
export CumulativeDistribution
export CurveBoxDistribution
export CurveDistribution
export DistributionConfiguration
export DistributionData
export DistributionGraph
export DistributionGraphConfiguration
export DistributionGraphData
export DistributionStyle
export DistributionsGraph
export DistributionsGraphConfiguration
export DistributionsGraphData
export HistogramDistribution
export ViolinBoxDistribution
export ViolinDistribution
export distribution_graph
export distributions_graph

using PlotlyBase

using ..Common
using ..Utilities
using ..Validations

import ..Common.AxisFacts
import ..Common.NOT_POSITIONED_REASON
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
import ..Utilities.add_labels!
import ..Utilities.add_sub_graph_domain_pixel_patch!
import ..Utilities.data_gaps
import ..Utilities.finalize_layout
import ..Utilities.graph_values_orientation
import ..Utilities.least_net_data_size
import ..Utilities.legend_side_panel_items
import ..Utilities.plotly_font
import ..Utilities.rotated_label_extent
import ..Utilities.set_layout_pixel_patches!
import ..Utilities.set_layout_ui_revision!
import ..Utilities.shown_indices
import ..Utilities.sub_graphs_gaps
import ..Utilities.trace_uid
import ..Utilities.vector_length
import ..Validations.Maybe

"""
Possible styles for visualizing a distribution:

`CurveDistribution` - a density curve (the default).

`ViolinDistribution` - same as a density curve but mirrored below the values axis.

`BoxDistribution` - a box with whiskers to show important distribution values.

`BoxOutliersDistribution` - a box with outlier points and whiskers to show important distribution values.

`CurveBoxDistribution` - combine a curve and a box.

`ViolinBoxDistribution` - combine a violin and a box.

`HistogramDistribution` - a histogram of the distribution.

`CumulativeDistribution` - a cumulative distribution (aka "CDF"). This one allows for additional configuration options.
"""
@enum DistributionStyle begin
    CurveDistribution
    ViolinDistribution
    BoxDistribution
    BoxOutliersDistribution
    CurveBoxDistribution
    ViolinBoxDistribution
    HistogramDistribution
    CumulativeDistribution
end

"""
    @kwdef mutable struct DistributionConfiguration <: Validated
        values_orientation::ValuesOrientation = HorizontalValues
        style::DistributionStyle = CurveDistribution
        line::LineConfiguration = LineConfiguration(; is_filled = true)
        normalize::Bool = false
        cumulative_descending::Bool = false
        points_title::Maybe{String} = nothing
    end

Configure the style of the distribution(s) in a graph.

The `values_orientation` will determine the overall orientation of the graph.

The `line.color` is chosen automatically by default. You can override it by the `color` of the
[`DistributionData`](@ref) (per distribution, when showing multiple ones). By default, the distribution is filled.
Plotly only allows for solid lines
for distributions, and always fills histogram plots without any line.

If `normalize` is set, the density axis shows the fraction of the entries instead of their count; this is only allowed
for `HistogramDistribution` and `CumulativeDistribution`. For a `CumulativeDistribution`, if `cumulative_descending` is
set, we count the entries down to some value (so the graph is descending) instead of up to some value (so the graph is
ascending).

The `points_title` (if any) titles the names of the values drawn as points in their hovers, as `title: name`.
"""
@kwdef mutable struct DistributionConfiguration <: Validated
    values_orientation::ValuesOrientation = HorizontalValues
    style::DistributionStyle = CurveDistribution
    line::LineConfiguration = LineConfiguration(; is_filled = true)
    normalize::Bool = false
    cumulative_descending::Bool = false
    points_title::Maybe{String} = nothing
end

function Common.visit_graph_parts(visitor::Function, part::DistributionConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(
    context::ValidationContext,
    distribution_configuration::DistributionConfiguration,
)::Nothing
    validate_field(context, "line", distribution_configuration.line)

    if distribution_configuration.line.style != SolidLine
        throw(ArgumentError("unsupported $(location(context)).line.style: $(distribution_configuration.line.style)"))
    end

    if distribution_configuration.style == HistogramDistribution
        if distribution_configuration.line.width !== nothing
            throw(
                ArgumentError(
                    "unsupported $(location(context)).line.width: $(distribution_configuration.line.width)\n" *
                    "for $(location(context)).style: $(distribution_configuration.style)",
                ),
            )
        end

        if !distribution_configuration.line.is_filled
            throw(
                ArgumentError(
                    "unsupported $(location(context)).line.is_filled: $(distribution_configuration.line.is_filled)\n" *
                    "for $(location(context)).style: $(distribution_configuration.style)",
                ),
            )
        end
    end

    if distribution_configuration.normalize &&
       !(distribution_configuration.style in (HistogramDistribution, CumulativeDistribution))
        throw(
            ArgumentError(
                "specified $(location(context)).normalize\n" *
                "for $(location(context)).style: $(distribution_configuration.style)",
            ),
        )
    end

    if distribution_configuration.cumulative_descending && distribution_configuration.style != CumulativeDistribution
        throw(
            ArgumentError(
                "specified $(location(context)).cumulative_descending\n" *
                "for non-cumulative $(location(context)).style: $(distribution_configuration.style)",
            ),
        )
    end

    return nothing
end

"""
    @kwdef mutable struct DistributionGraphConfiguration <: AbstractGraphConfiguration
        figure::FigureConfiguration = FigureConfiguration()
        distribution::DistributionConfiguration = DistributionConfiguration()
        value_axis::AxisConfiguration = AxisConfiguration()
        value_bands::BandsConfiguration = BandsConfiguration()
        density_axis::AxisConfiguration = AxisConfiguration()
        cumulative_bands::BandsConfiguration = BandsConfiguration()
    end

Configure a graph for showing a single distribution. The `density_axis` configures the inner density axis (the bin
counts for a `HistogramDistribution`, the cumulative scale for a `CumulativeDistribution`). The other styles have no
meaningful density scale, so their density axis has no ticks and isn't numeric. Then only its `title` and `title_font`
have an effect, and specifying any other field is an error (see [`is_relevant_field`](@ref)). The density axis is titled
by the distribution's `name`, or else by the `density_axis.title`. It can't have a `log_base`, and its `percent`
requires the `distribution.normalize`. The `cumulative_bands` are only used if the `distribution.style` is
`CumulativeDistribution`; their offsets are always in fractions (between 0 and 1) regardless of the
`distribution.normalize` and `density_axis.scale.percent` settings.

Neither axis is positioned (see [`AxisConfiguration`](@ref)), so their `position` and `position_value` have no effect.
"""
@kwdef mutable struct DistributionGraphConfiguration <: AbstractGraphConfiguration
    figure::FigureConfiguration = FigureConfiguration()
    distribution::DistributionConfiguration = DistributionConfiguration()
    value_axis::AxisConfiguration = AxisConfiguration()
    value_bands::BandsConfiguration = BandsConfiguration()
    density_axis::AxisConfiguration = AxisConfiguration()
    cumulative_bands::BandsConfiguration = BandsConfiguration()
end

function Common.visit_graph_parts(visitor::Function, part::DistributionGraphConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Common.axis_facts(configuration::DistributionGraphConfiguration, axis_field::Symbol)::AxisFacts
    return distributions_axis_facts(configuration.distribution, axis_field; is_separate = false)
end

# The facts of an axis of a distribution(s) graph (other than the series axis), of the `distribution_configuration`.
# No axis is positioned. The density axis of a style other than a histogram or a cumulative one has no ticks and no
# scale. If `is_separate` (sub-graphs), it has no title either.
function distributions_axis_facts(
    distribution_configuration::DistributionConfiguration,
    axis_field::Symbol;
    is_separate::Bool,
)::AxisFacts
    if axis_field == :value_axis
        return AxisFacts(; not_positioned_reason = NOT_POSITIONED_REASON)
    end

    @assert axis_field == :density_axis
    if is_separate
        no_title_reason = "with graph.configuration.sub_graphs.separate"
    else
        no_title_reason = nothing
    end
    if distribution_configuration.style in (HistogramDistribution, CumulativeDistribution)
        no_scale_reason = nothing
    else
        no_scale_reason = "for graph.configuration.distribution.style: $(distribution_configuration.style)"
    end
    return AxisFacts(;
        no_title_reason,
        no_ticks_reason = no_scale_reason,
        not_numeric_reason = no_scale_reason,
        not_positioned_reason = NOT_POSITIONED_REASON,
    )
end

# Validate the value and density axes of a distribution(s) graph's `configuration`. The density axis can't be on a log
# scale.
function validate_distributions_axes(  # NOFLOSS
    context::ValidationContext,
    configuration::AbstractGraphConfiguration,
)::Nothing
    validate_field(context, "value_axis", configuration.value_axis)
    validate_axis_fields(context, configuration, "value_axis")

    validate_field(context, "density_axis", configuration.density_axis)
    if configuration.density_axis.scale.log_base !== nothing
        throw(
            ArgumentError(
                "unsupported $(location(context)).density_axis.scale.log_base: " *
                "$(configuration.density_axis.scale.log_base)",
            ),
        )
    end
    validate_axis_fields(context, configuration, "density_axis")

    return nothing
end

function Validations.validate(
    context::ValidationContext,
    configuration::DistributionGraphConfiguration,
)::Maybe{AbstractString}
    validate_field(context, "figure", configuration.figure)
    validate_field(context, "distribution", configuration.distribution)
    validate_distributions_axes(context, configuration)
    validate_field(context, "value_bands", configuration.value_bands, configuration.value_axis)
    validate_field(context, "cumulative_bands", configuration.cumulative_bands)

    if configuration.density_axis.scale.percent && !configuration.distribution.normalize
        throw(
            ArgumentError(
                "specified $(location(context)).density_axis.scale.percent\n" *
                "without $(location(context)).distribution.normalize",
            ),
        )
    end

    if configuration.distribution.style != CumulativeDistribution
        if configuration.cumulative_bands.low.offset !== nothing ||
           configuration.cumulative_bands.middle.offset !== nothing ||
           configuration.cumulative_bands.high.offset !== nothing
            throw(
                ArgumentError(
                    "specified $(location(context)).cumulative_bands\n" *
                    "for non-cumulative $(location(context)).distribution.style: $(configuration.distribution.style)",
                ),
            )
        end
    end

    return nothing
end

"""
    @kwdef mutable struct DistributionsGraphConfiguration <: AbstractGraphConfiguration
        figure::FigureConfiguration = FigureConfiguration()
        distribution::DistributionConfiguration = DistributionConfiguration()
        value_axis::AxisConfiguration = AxisConfiguration()
        value_bands::BandsConfiguration = BandsConfiguration()
        density_axis::AxisConfiguration = AxisConfiguration()
        series_axis::AxisConfiguration = AxisConfiguration()
        sub_graphs::SubGraphsConfiguration = SubGraphsConfiguration(; separate = true)
    end

Configure a graph for showing multiple distributions.

This is similar to [`DistributionGraphConfiguration`](@ref), with additions to deal with having multiple distributions.
The `density_axis` configures the inner density axis as in the single-distribution graph, except for its title. If the
distributions are overlaid, the inner density axis is titled by the `density_axis_title` of the data, or else by the
`density_axis.title`. With separate sub-graphs, the inner density axes have no title, so the `density_axis.title` and
`title_font` have no effect.

By default, the distributions are plotted next to each other, each in its own sub-graph (see
[`SubGraphsConfiguration`](@ref)). If `sub_graphs.separate` is false, overlay the distributions on top of each other;
this can't be done for the box styles. Overlaid histograms are half-transparent, so the ones below show through.

With separate sub-graphs, the `series_axis` configures the cross-series names axis (the per-series names shown next to
the sub-graphs). It isn't numeric, so its `scale`, `show_grid` and `grid_color` have no effect. The `show_ticks` says
whether to show the names. By default (no `ticks_angle`) the names are shown parallel to the axis, as if they were its
title. With overlaid distributions, the `series_axis` isn't drawn, so none of its fields has an effect.

No axis is positioned, as in the single-distribution graph (see [`AxisConfiguration`](@ref)), so their `position` and
`position_value` have no effect. Specifying a field which has no effect is an error (see [`is_relevant_field`](@ref)).
"""
@kwdef mutable struct DistributionsGraphConfiguration <: AbstractGraphConfiguration
    figure::FigureConfiguration = FigureConfiguration()
    distribution::DistributionConfiguration = DistributionConfiguration()
    value_axis::AxisConfiguration = AxisConfiguration()
    value_bands::BandsConfiguration = BandsConfiguration()
    density_axis::AxisConfiguration = AxisConfiguration()
    series_axis::AxisConfiguration = AxisConfiguration()
    sub_graphs::SubGraphsConfiguration = SubGraphsConfiguration(; separate = true)
end

function Common.visit_graph_parts(
    visitor::Function,
    part::DistributionsGraphConfiguration,
    visited::Base.IdSet,
)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(
    context::ValidationContext,
    configuration::DistributionsGraphConfiguration,
)::Maybe{AbstractString}
    validate_field(context, "figure", configuration.figure)
    validate_field(context, "distribution", configuration.distribution)
    validate_field(context, "sub_graphs", configuration.sub_graphs)

    if !configuration.sub_graphs.separate && configuration.distribution.style in
       (BoxDistribution, BoxOutliersDistribution, ViolinBoxDistribution, CurveBoxDistribution)
        throw(ArgumentError("overlay (no $(location(context)).sub_graphs.separate) for box distributions"))
    end

    validate_distributions_axes(context, configuration)
    validate_field(context, "value_bands", configuration.value_bands, configuration.value_axis)

    if configuration.density_axis.scale.percent && !configuration.distribution.normalize
        throw(
            ArgumentError(
                "specified $(location(context)).density_axis.scale.percent\n" *
                "without $(location(context)).distribution.normalize",
            ),
        )
    end

    validate_field(context, "series_axis", configuration.series_axis)
    validate_axis_fields(context, configuration, "series_axis")

    return nothing
end

# The series axis shows the names of the series, and only if they are in separate sub-graphs.
function Common.axis_facts(configuration::DistributionsGraphConfiguration, axis_field::Symbol)::AxisFacts
    if axis_field != :series_axis
        return distributions_axis_facts(
            configuration.distribution,
            axis_field;
            is_separate = configuration.sub_graphs.separate,
        )
    elseif configuration.sub_graphs.separate
        return AxisFacts(;
            not_numeric_reason = "for the cross-series names",
            not_positioned_reason = NOT_POSITIONED_REASON,
        )
    else
        overlay_reason = "for overlay (no graph.configuration.sub_graphs.separate)"
        return AxisFacts(;
            no_title_reason = overlay_reason,
            no_ticks_reason = overlay_reason,
            not_numeric_reason = overlay_reason,
            not_positioned_reason = NOT_POSITIONED_REASON,
        )
    end
end

"""
    @kwdef mutable struct DistributionData <: AbstractPartData
        values::VectorValuesData = VectorValuesData()
        points::VectorEntitiesData = VectorEntitiesData()
        name::Maybe{String} = nothing
        hover::Maybe{String} = nothing
        is_shown::Bool = true
        color::Maybe{String} = nothing
    end

One distribution of a [`DistributionGraphData`](@ref) or a [`DistributionsGraphData`](@ref). The `values` are required
and numeric; their title is the value axis title (shared by all the distributions of a multiple distributions graph).
The `points` hold the hovers and mask of these values; masked values are left out of the distribution. Hovers are shown
for the values that are drawn as points (along the cumulative curve, or the outliers of a box). The `hover` (if any) is
prefixed to the hover of each value. The `name` is used as the name of the density axis, or (in a multiple
distributions graph) as the cross-series name or the legend entry. A distribution which is not `is_shown` is left out
of a multiple distributions graph. The `color` overrides the configuration for this distribution; a `nothing` means the
configuration default is used.
"""
@kwdef mutable struct DistributionData <: AbstractPartData
    values::VectorValuesData = VectorValuesData()
    points::VectorEntitiesData = VectorEntitiesData()
    name::Maybe{String} = nothing
    hover::Maybe{String} = nothing
    is_shown::Bool = true
    color::Maybe{String} = nothing
end

function Common.visit_graph_parts(visitor::Function, part::DistributionData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, distribution::DistributionData)::Nothing
    validate_numeric_values(context, "values.vector", distribution.values.vector; is_required = true)

    values = distribution.values.vector
    @assert values !== nothing
    validate_vector_is_not_empty(context, "values.vector", values)
    n_values = vector_length(values)

    validate_hover_lines_length(context, "points", distribution.points.hover_lines, "values.vector", n_values)
    validate_vector_length(context, "points.mask", distribution.points.mask, "values.vector", n_values)
    if distribution.is_shown
        validate_mask_is_not_empty(context, "points.mask", distribution.points.mask)
    end
    validate_entities_order(context, "points", distribution.points, "values.vector", n_values; is_ordered = false)

    validate_in(context, "color") do
        validate_is_color(context, distribution.color)
        return nothing
    end

    return nothing
end

"""
    @kwdef mutable struct DistributionGraphData <: AbstractGraphData
        figure_title::Maybe{String} = nothing
        distribution::DistributionData = DistributionData()
        value_bands::BandsData = BandsData()
        cumulative_bands::BandsData = BandsData()
    end

The data for a single distribution graph: the `distribution` (see [`DistributionData`](@ref)), whose `is_shown` must
be `true`. By default, all the titles are empty. You can specify the overall `figure_title`. You can also specify the
`value_bands` offsets here, if they are more of a data than a configuration parameter in the specific graph. This will
override whatever is specified in the configuration.

The `cumulative_bands` should only be specified if the `distribution.style` is `CumulativeDistribution`.
"""
@kwdef mutable struct DistributionGraphData <: AbstractGraphData
    figure_title::Maybe{String} = nothing
    distribution::DistributionData = DistributionData()
    value_bands::BandsData = BandsData()
    cumulative_bands::BandsData = BandsData()
end

function Common.visit_graph_parts(visitor::Function, part::DistributionGraphData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, data::DistributionGraphData)::Maybe{AbstractString}
    validate_in(context, "distribution") do
        validate(context, data.distribution)
        return nothing
    end
    if !data.distribution.is_shown
        throw(ArgumentError("not is_shown $(location(context)).distribution"))
    end
    return nothing
end

"""
    @kwdef mutable struct DistributionsGraphData <: AbstractGraphData
        figure_title::Maybe{String} = nothing
        distributions::Vector{DistributionData} = DistributionData[]
        order::Maybe{Vector{Int32}} = nothing
        density_axis_title::Maybe{String} = nothing
        series_axis_title::Maybe{String} = nothing
        value_bands::BandsData = BandsData()
    end

The data for a multiple distributions graph, a [`DistributionData`](@ref) per distribution. By default, all the titles
are empty. You can specify the overall `figure_title`. The value axis title is the title of the `values` of the
distributions: all the distributions that give one must give the same.

If `order` is specified, we reorder the distributions accordingly. This allows controlling which distributions will
appear on top of the others.

The `density_axis_title` titles the inner density axis. The `series_axis_title` titles the cross-series names axis and
may only be specified with separate sub-graphs (`sub_graphs.separate`). At most one of the two may be specified; with
separate sub-graphs, whichever is given is used to title the series axis.
"""
@kwdef mutable struct DistributionsGraphData <: AbstractGraphData
    figure_title::Maybe{String} = nothing
    distributions::Vector{DistributionData} = DistributionData[]
    order::Maybe{Vector{Int32}} = nothing
    density_axis_title::Maybe{String} = nothing
    series_axis_title::Maybe{String} = nothing
    value_bands::BandsData = BandsData()
end

function Common.visit_graph_parts(visitor::Function, part::DistributionsGraphData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, data::DistributionsGraphData)::Maybe{AbstractString}
    validate_vector_is_not_empty(context, "distributions", data.distributions)

    validate_vector_length(context, "order", data.order, "distributions", length(data.distributions))

    validate_vector_entries(context, "distributions", data.distributions) do _, distribution
        validate(context, distribution)
        return nothing
    end
    validate_some_are_shown(context, "distributions", data.distributions)

    return nothing
end

"""
A graph for visualizing a single distribution. See [`DistributionGraphData`](@ref) and
[`DistributionGraphConfiguration`](@ref).
"""
const DistributionGraph = Graph{DistributionGraphData, DistributionGraphConfiguration}

"""
    distribution_graph(;
        [figure_title::Maybe{AbstractString} = nothing,
        distribution::DistributionData = DistributionData(),
        value_bands::BandsData = BandsData(),
        cumulative_bands::BandsData = BandsData(),
        configuration::DistributionGraphConfiguration = DistributionGraphConfiguration()]
    )::DistributionGraph

Create a [`DistributionGraph`](@ref) by initializing only the [`DistributionGraphData`](@ref) fields (with an optional
[`DistributionGraphConfiguration`](@ref)).
"""
function distribution_graph(;
    figure_title::Maybe{AbstractString} = nothing,
    distribution::DistributionData = DistributionData(),
    value_bands::BandsData = BandsData(),
    cumulative_bands::BandsData = BandsData(),
    configuration::DistributionGraphConfiguration = DistributionGraphConfiguration(),
)::DistributionGraph
    return DistributionGraph(
        DistributionGraphData(; figure_title, distribution, value_bands, cumulative_bands),
        configuration,
    )
end

"""
A graph for visualizing multiple distributions. See [`DistributionsGraphData`](@ref) and
[`DistributionsGraphConfiguration`](@ref).
"""
const DistributionsGraph = Graph{DistributionsGraphData, DistributionsGraphConfiguration}

"""
    distributions_graph(;
        [figure_title::Maybe{AbstractString} = nothing,
        distributions::AbstractVector{DistributionData} = DistributionData[],
        order::Maybe{AbstractVector{<:Integer}} = nothing,
        density_axis_title::Maybe{AbstractString} = nothing,
        series_axis_title::Maybe{AbstractString} = nothing,
        value_bands::BandsData = BandsData(),
        configuration::DistributionsGraphConfiguration = DistributionsGraphConfiguration()]
    )::DistributionsGraph

Create a [`DistributionsGraph`](@ref) by initializing only the [`DistributionsGraphData`](@ref) fields (with an optional
[`DistributionsGraphConfiguration`](@ref)).
"""
function distributions_graph(;
    figure_title::Maybe{AbstractString} = nothing,
    distributions::AbstractVector{DistributionData} = DistributionData[],
    order::Maybe{AbstractVector{<:Integer}} = nothing,
    density_axis_title::Maybe{AbstractString} = nothing,
    series_axis_title::Maybe{AbstractString} = nothing,
    value_bands::BandsData = BandsData(),
    configuration::DistributionsGraphConfiguration = DistributionsGraphConfiguration(),
)::DistributionsGraph
    return DistributionsGraph(
        DistributionsGraphData(;
            figure_title,
            distributions,
            order,
            density_axis_title,
            series_axis_title,
            value_bands,
        ),
        configuration,
    )
end

function graph_values_orientation(  # NOFLOSS
    graph::Union{DistributionGraph, DistributionsGraph},
)::Maybe{ValuesOrientation}
    return graph.configuration.distribution.values_orientation
end

# The title of the value axis, taken from the values of the distribution(s).
function value_axis_title(graph::DistributionGraph)::Maybe{AbstractString}
    return graph.data.distribution.values.title
end

function value_axis_title(graph::DistributionsGraph)::Maybe{AbstractString}
    return shared_values_title(
        ValidationContext(["graph.data"]),
        "distributions",
        "values",
        VectorValuesData[distribution.values for distribution in graph.data.distributions],
    )
end

# The indices of the distributions of a multiple distributions graph which are actually drawn, in the order they are
# drawn in (that is, reordered by the `order`, skipping the ones that are not `is_shown`).
function displayed_distributions(graph::DistributionsGraph)::AbstractVector{<:Integer}
    distributions = graph.data.distributions
    return shown_indices(prefer_data(graph.data.order, 1:length(distributions)), distributions)
end

# The values of a distribution which are actually drawn (that is, not masked).
function displayed_values(distribution::DistributionData)::AbstractVector{<:Real}
    values = numeric_values(distribution.values)
    @assert values !== nothing
    return masked_values(values, distribution.points.mask, nothing)
end

# The hovers of the drawn values of a distribution, if any: the `hover` of the distribution prefixed to the `hovers` of
# its `points`, whose names are titled by the `points_title`.
function displayed_hovers(
    distribution::DistributionData,
    n_values::Integer;
    points_title::Maybe{AbstractString},
)::Maybe{AbstractVector{<:AbstractString}}
    hover = distribution.hover
    return joined_hovers(
        hover === nothing ? nothing : fill(hover, n_values),
        masked_values(
            entities_hovers(distribution.points; names_title = points_title),
            distribution.points.mask,
            nothing,
        ),
    )
end

# Collect the hidden values of a distribution into the implicit range of the value axis (if the axis includes them).
function collect_hidden_values_range!(
    implicit_values_range::MaybeRange,
    value_axis::AxisConfiguration,
    distribution::DistributionData,
)::Nothing
    values = numeric_values(distribution.values)
    @assert values !== nothing
    collect_hidden_range!(
        implicit_values_range,
        value_axis.scale,
        scale_axis_values(value_axis.scale, values; clamp = false),
        distribution.points.mask,
    )
    return nothing
end

function Common.validate_graph(graph::DistributionGraph)::Nothing
    values = numeric_values(graph.data.distribution.values)
    @assert values !== nothing
    validate_values(
        ValidationContext(["graph.data.distribution.values.vector"]),
        values,
        ValidationContext(["graph.configuration.value_axis"]),
        graph.configuration.value_axis,
    )

    validate_graph_bands(
        "value_bands",
        graph.configuration.value_bands,
        graph.data.value_bands,
        graph.configuration.value_axis,
    )

    validate_graph_bands("cumulative_bands", graph.configuration.cumulative_bands, graph.data.cumulative_bands)

    return nothing
end

function Common.validate_graph(graph::DistributionsGraph)::Nothing
    for (index, distribution) in enumerate(graph.data.distributions)
        values = numeric_values(distribution.values)
        @assert values !== nothing
        validate_values(
            ValidationContext(["graph.data.distributions", index, "values.vector"]),
            values,
            ValidationContext(["graph.configuration.value_axis"]),
            graph.configuration.value_axis,
        )
    end

    validate_graph_bands(
        "value_bands",
        graph.configuration.value_bands,
        graph.data.value_bands,
        graph.configuration.value_axis,
    )

    if graph.data.density_axis_title !== nothing && graph.data.series_axis_title !== nothing
        throw(ArgumentError(chomp("""
                                  can't specify both graph.data.density_axis_title: $(graph.data.density_axis_title)
                                  and graph.data.series_axis_title: $(graph.data.series_axis_title)
                                  """)))
    end

    if graph.data.series_axis_title !== nothing && !graph.configuration.sub_graphs.separate
        throw(ArgumentError(chomp("""
                                  can't specify graph.data.series_axis_title: $(graph.data.series_axis_title)
                                  for overlay (no graph.configuration.sub_graphs.separate)
                                  """)))
    end

    return nothing
end

function Common.graph_to_figure(graph::DistributionGraph; kind::FigureKind = PlainFigure)::PlotlyFigure
    validate(ValidationContext(["graph"]), graph)

    traces = Vector{GenericTrace}()

    implicit_values_range = MaybeRange()

    distribution = graph.data.distribution
    values = displayed_values(distribution)
    hovers = displayed_hovers(
        distribution,
        vector_length(values);
        points_title = graph.configuration.distribution.points_title,
    )

    push!(
        traces,
        distribution_trace(;
            distribution_index = nothing,
            values,
            hovers,
            name = prefer_data(distribution.name, "Trace"),
            color = prefer_data(distribution.color, graph.configuration.distribution.line.color),
            width = graph.configuration.distribution.line.width,
            is_filled = graph.configuration.distribution.line.is_filled,
            configuration = graph.configuration,
            implicit_values_range,
            is_one_of_many = false,
        ),
    )
    collect_hidden_values_range!(implicit_values_range, graph.configuration.value_axis, distribution)

    if graph.configuration.value_axis.scale.log_base === Log10Base
        push_twin_log_axis_traces!(
            traces;
            letter = graph.configuration.distribution.values_orientation == VerticalValues ? "y" : "x",
            twin_index = 2,
        )
    end

    # Each pass of the layout records its own pixel patches; the last pass is the final one.
    final_pixel_patches = Ref{Maybe{PixelPatches}}(nothing)
    layout = finalize_layout(graph) do graph, plot_size
        final_pixel_patches[] = kind === ScriptedFigure ? PixelPatches() : nothing
        return distribution_layout(;
            graph,
            implicit_values_range,
            legend_labels = String[],
            has_hovers = hovers !== nothing,
            plot_size,
            pixel_patches = final_pixel_patches[],
        )
    end
    set_layout_pixel_patches!(layout, final_pixel_patches[])
    set_layout_ui_revision!(layout, graph, kind)
    return plotly_figure(traces, layout)
end

function Common.graph_to_figure(graph::DistributionsGraph; kind::FigureKind = PlainFigure)::PlotlyFigure
    validate(ValidationContext(["graph"]), graph)

    implicit_values_range = MaybeRange()

    distributions_indices = displayed_distributions(graph)
    n_distributions = length(distributions_indices)

    traces = Vector{GenericTrace}()
    has_hovers = false
    legend_labels = String[]

    for (position, index) in enumerate(distributions_indices)
        distribution = graph.data.distributions[index]
        values = displayed_values(distribution)
        hovers = displayed_hovers(
            distribution,
            vector_length(values);
            points_title = graph.configuration.distribution.points_title,
        )
        has_hovers |= hovers !== nothing
        name = distribution.name
        if !graph.configuration.sub_graphs.separate && name !== nothing
            push!(legend_labels, name)
        end

        push!(
            traces,
            distribution_trace(;
                distribution_index = index,
                values,
                hovers,
                name = distribution.name,
                color = prefer_data(distribution.color, graph.configuration.distribution.line.color),
                width = graph.configuration.distribution.line.width,
                is_filled = graph.configuration.distribution.line.is_filled,
                configuration = graph.configuration,
                sub_graph = SubGraph(;
                    index = position,
                    n_graphs = n_distributions,
                    graphs_gap = sub_graphs_gap(graph.configuration.sub_graphs),
                ),
                implicit_values_range,
                scale_group = "Distributions",
                is_one_of_many = !graph.configuration.sub_graphs.separate,
            ),
        )
        collect_hidden_values_range!(implicit_values_range, graph.configuration.value_axis, distribution)
    end

    if graph.configuration.value_axis.scale.log_base === Log10Base
        push_twin_log_axis_traces!(
            traces;
            letter = graph.configuration.distribution.values_orientation == VerticalValues ? "y" : "x",
            twin_index = 2,
            n_cross_axes = graph.configuration.sub_graphs.separate ? n_distributions : 1,
        )
    end

    # Each pass of the layout records its own pixel patches; the last pass is the final one.
    final_pixel_patches = Ref{Maybe{PixelPatches}}(nothing)

    # Rebound, so the closure doesn't box it.
    layout = let has_hovers = has_hovers
        finalize_layout(graph) do graph, plot_size
            final_pixel_patches[] = kind === ScriptedFigure ? PixelPatches() : nothing
            return distribution_layout(;
                graph,
                implicit_values_range,
                legend_labels,
                has_hovers,
                plot_size,
                pixel_patches = final_pixel_patches[],
            )
        end
    end
    set_layout_pixel_patches!(layout, final_pixel_patches[])
    set_layout_ui_revision!(layout, graph, kind)
    return plotly_figure(traces, layout)
end

function data_gaps(graph::DistributionsGraph)::PixelsSpent
    # The distributions are placed along the density axis.
    gaps = sub_graphs_gaps(;
        n_graphs = length(displayed_distributions(graph)),
        graphs_gap = sub_graphs_gap(graph.configuration.sub_graphs),
    )
    if graph.configuration.distribution.values_orientation == VerticalValues
        return PixelsSpent(gaps, Pair{String, Int}[])
    else
        return PixelsSpent(Pair{String, Int}[], gaps)
    end
end

function least_net_data_size(graph::DistributionsGraph)::PixelSize
    # Each separate sub-graph (a distribution) is at least the `minimal_size` along the density axis, which the
    # sub-graphs are placed along.
    minimal_net_data_size = graph.configuration.figure.minimal_net_data_size
    sub_graphs = graph.configuration.sub_graphs
    if !sub_graphs.separate
        return minimal_net_data_size
    end
    least_length = length(displayed_distributions(graph)) * sub_graphs.minimal_size
    if graph.configuration.distribution.values_orientation == VerticalValues
        return PixelSize(max(minimal_net_data_size.width, least_length), minimal_net_data_size.height)
    else
        return PixelSize(minimal_net_data_size.width, max(minimal_net_data_size.height, least_length))
    end
end

# The (descending, normalized, percent) flags controlling the cumulative density axis, taken from the `distribution` and
# `density_axis` configurations.
function cumulative_density_flags(  # NOFLOSS
    configuration::Union{DistributionGraphConfiguration, DistributionsGraphConfiguration},
)::Tuple{Bool, Bool, Bool}
    return (
        configuration.distribution.cumulative_descending,
        configuration.distribution.normalize,
        configuration.density_axis.scale.percent,
    )
end

# The Plotly `histnorm` for a histogram's density axis: counts (`nothing`), fraction (`"probability"`) or percent.
function histogram_density_histnorm(  # NOFLOSS
    configuration::Union{DistributionGraphConfiguration, DistributionsGraphConfiguration},
)::Maybe{AbstractString}
    if configuration.distribution.style != HistogramDistribution
        return nothing
    elseif configuration.density_axis.scale.percent
        return "percent"
    elseif configuration.distribution.normalize
        return "probability"
    else
        return nothing
    end
end

# The widest range Plotly may pick for a histogram's density axis, for estimating its labels: up to the `n_values`
# (the most values in one distribution), or up to 1 or 100 when the counts are fractions or percents.
function histogram_density_labels_range(  # NOFLOSS
    configuration::Union{DistributionGraphConfiguration, DistributionsGraphConfiguration},
    n_values::Integer,
)::Range
    histnorm = histogram_density_histnorm(configuration)
    if histnorm == "percent"
        return Range(; minimum = 0, maximum = 100)
    elseif histnorm == "probability"
        return Range(; minimum = 0, maximum = 1)
    else
        return Range(; minimum = 0, maximum = n_values)
    end
end

# The trace of a distribution. Its `uid` is of the distribution, by its `distribution_index` (if any).
function distribution_trace(;  # NOFLOSS
    distribution_index::Maybe{Integer},
    values::AbstractVector{<:Real},
    hovers::Maybe{AbstractVector{<:AbstractString}},
    name::Maybe{AbstractString},
    color::Maybe{AbstractString},
    width::Maybe{Real},
    is_filled::Bool,
    configuration::Union{DistributionGraphConfiguration, DistributionsGraphConfiguration},
    sub_graph::Maybe{SubGraph} = nothing,
    implicit_values_range::MaybeRange,
    scale_group::Maybe{AbstractString} = nothing,
    is_one_of_many::Bool,
)::GenericTrace
    scaled_values = scale_axis_values(configuration.value_axis.scale, values; clamp = false, copy = true)
    collect_range!(implicit_values_range, scaled_values)
    uid = trace_uid("Distribution", distribution_index, nothing)

    xaxis_index, x0, yaxis_index, y0 = plotly_sub_graph_axes(;
        basis_sub_graph = sub_graph,
        values_orientation = configuration.distribution.values_orientation,
    )

    if configuration.distribution.style == CumulativeDistribution
        n_values = length(scaled_values)

        permutation = sortperm(scaled_values)
        scaled_values = scaled_values[permutation]
        if hovers !== nothing
            hovers = hovers[permutation]
        end
        cumulative_values = Float32.(collect(1:n_values))

        is_descending, is_normalized, is_percent = cumulative_density_flags(configuration)

        if is_descending
            reverse!(cumulative_values)
        end

        if is_percent
            cumulative_values .*= 100 / n_values
        elseif is_normalized
            cumulative_values ./= n_values
        end

        mask = fill(true, n_values)
        did_mask = false
        for index in 2:(n_values - 1)
            if scaled_values[index - 1] == scaled_values[index] == scaled_values[index + 1]
                mask[index] = false
                did_mask = true
            end
        end

        if did_mask
            scaled_values = scaled_values[mask]
            cumulative_values = cumulative_values[mask]
            hovers = masked_values(hovers, mask, nothing)
        end

        if configuration.distribution.values_orientation == VerticalValues
            xs = cumulative_values
            ys = scaled_values
            full = "tozerox"
        elseif configuration.distribution.values_orientation == HorizontalValues
            xs = scaled_values
            ys = cumulative_values
            full = "tozeroy"
        else
            @assert false
        end

        return Core.invokelatest(
            scatter;
            x = xs,
            y = ys,
            xaxis = plotly_axis("x", xaxis_index; short = true, force = is_one_of_many),
            yaxis = plotly_axis("y", yaxis_index; short = true, force = is_one_of_many),
            x0,
            y0,
            mode = "lines",
            name,
            text = hovers,
            hovertemplate = hovers === nothing ? nothing : "%{text}<extra></extra>",
            hoverinfo = hovers === nothing ? "none" : nothing,
            line_color = color,
            line_width = width,
            fill = is_filled ? full : "none",
            uid,
        )::GenericTrace{Dict{Symbol, Any}}

    else # All other styles
        orientation = nothing
        if configuration.distribution.values_orientation == VerticalValues
            ys = scaled_values
            xs = nothing
            if configuration.distribution.style != HistogramDistribution
                orientation = "v"
                if is_one_of_many
                    xs = fill("X", length(ys))
                end
            end

        elseif configuration.distribution.values_orientation == HorizontalValues
            xs = scaled_values
            ys = nothing
            if configuration.distribution.style != HistogramDistribution
                orientation = "h"
                if is_one_of_many
                    ys = fill("Y", length(xs))
                end
            end

        else
            @assert false
        end

        if configuration.distribution.style == BoxOutliersDistribution
            boxpoints = "outliers"
        elseif configuration.distribution.style == BoxDistribution
            boxpoints = false
        else
            boxpoints = nothing
        end

        is_histogram = configuration.distribution.style == HistogramDistribution
        if configuration.distribution.style in (BoxDistribution, BoxOutliersDistribution)
            tracer = box
        elseif is_histogram
            tracer = histogram
        else
            tracer = violin
        end

        # Only the values drawn as points have hovers, so a histogram (which draws none) has no hover.
        if is_histogram
            points_hovers = nothing
        else
            points_hovers = hovers
        end

        return Core.invokelatest(
            tracer;
            x = xs,
            y = ys,
            xaxis = plotly_axis("x", xaxis_index; short = true, force = is_one_of_many),
            yaxis = plotly_axis("y", yaxis_index; short = true, force = is_one_of_many),
            x0,
            y0,
            histnorm = histogram_density_histnorm(configuration),
            orientation,
            side = if configuration.distribution.style in (CurveDistribution, CurveBoxDistribution)
                "positive"
            else
                nothing
            end,
            box_visible = configuration.distribution.style in
                          (BoxDistribution, ViolinBoxDistribution, CurveBoxDistribution),
            boxpoints,
            name,
            text = points_hovers,
            # The hover is the text alone, on the points alone, without Plotly's statistics of the whole distribution.
            hovertemplate = points_hovers === nothing ? nothing : "%{text}<extra></extra>",
            hoveron = points_hovers === nothing ? nothing : "points",
            hoverinfo = points_hovers === nothing ? "none" : nothing,
            # A histogram has neither a line nor a fill color, only the color of its bars.
            line_color = is_histogram ? nothing : color,
            line_width = is_histogram ? nothing : width,
            fillcolor = is_filled && !is_histogram ? fill_color(color) : nothing,
            marker_color = is_histogram ? color : nothing,
            # Overlaid histograms are half-transparent, like the fills of the other styles.
            opacity = is_histogram && is_one_of_many ? 0.5 : nothing,
            scalegroup = scale_group,
            spanmode = "hard",
            uid,
        )::GenericTrace{Dict{Symbol, Any}}
    end
end

function distribution_layout(;  # NOFLOSS
    graph::Union{DistributionGraph, DistributionsGraph},
    implicit_values_range::MaybeRange,
    legend_labels::AbstractVector{<:AbstractString},
    has_hovers::Bool,
    plot_size::GenericSize{Float32},
    pixel_patches::Maybe{PixelPatches} = nothing,
)::Layout
    has_legend = !isempty(legend_labels)
    # The distributions are placed along the density axis.
    pixel_length =
        graph.configuration.distribution.values_orientation == VerticalValues ? plot_size.width : plot_size.height
    scaled_values_range = final_scaled_range(implicit_values_range, graph.configuration.value_axis)

    shapes = Shape[]

    if graph.configuration.distribution.values_orientation == VerticalValues
        value_axis_letter = "y"
        density_axis_letter = "x"
    elseif graph.configuration.distribution.values_orientation == HorizontalValues
        value_axis_letter = "x"
        density_axis_letter = "y"
    else
        @assert false
    end

    # Only the density axis is split per distribution; the value axis is shared by all of them, so the value bands
    # apply to a graph of multiple distributions just as they do to a graph of a single one. They are pushed once per
    # sub-graph, using its own density axis, so they do not stretch across the gaps between the distributions.
    if graph isa DistributionsGraph && graph.configuration.sub_graphs.separate
        n_sub_graphs = length(displayed_distributions(graph))
    else
        n_sub_graphs = 1
    end

    for sub_graph_index in 1:n_sub_graphs
        cross_ref = "$(plotly_axis(density_axis_letter, sub_graph_index; short = true, force = true)) domain"
        if graph.configuration.distribution.values_orientation == VerticalValues
            push_horizontal_bands_shapes(
                shapes,
                graph.configuration.value_axis,
                scaled_values_range,
                graph.data.value_bands,
                graph.configuration.value_bands;
                cross_ref,
            )
        elseif graph.configuration.distribution.values_orientation == HorizontalValues
            push_vertical_bands_shapes(
                shapes,
                graph.configuration.value_axis,
                scaled_values_range,
                graph.data.value_bands,
                graph.configuration.value_bands;
                cross_ref,
            )
        end
    end

    sides_content = SidesContent(graph; plot_size)
    layout = plotly_layout(
        graph.configuration.figure;
        sides_content,
        title = graph.data.figure_title,
        has_legend,
        has_hovers,
        shapes,
    )

    # A histogram's bins touch, and overlaid histograms are drawn over each other rather than side by side.
    if graph.configuration.distribution.style == HistogramDistribution
        layout["bargap"] = 0
        layout["barmode"] = "overlay"
    end

    # Plotly computes the distributions (bins, densities, quartiles) from the values it is given, so it must be given
    # the scaled (log) values even when showing the ticks of the real values.
    if graph.configuration.value_axis.scale.log_base === Log10Base
        set_layout_twin_log_axis!(;
            layout,
            letter = value_axis_letter,
            twin_index = 2,
            axis_configuration = graph.configuration.value_axis,
            title = prefer_data(value_axis_title(graph), graph.configuration.value_axis.title),
            range = scaled_values_range,
            sides_content,
        )
    else
        set_layout_axis!(
            layout,
            "$(value_axis_letter)axis",
            graph.configuration.value_axis;
            sides_content,
            title = prefer_data(value_axis_title(graph), graph.configuration.value_axis.title),
            range = scaled_values_range,
        )
    end

    if graph.configuration.distribution.style == CumulativeDistribution
        if graph isa DistributionGraph
            density_axis = graph.configuration.density_axis
            _, is_normalized, is_percent = cumulative_density_flags(graph.configuration)

            if is_percent
                cumulative_maximum = 100
                cumulative_bands_scale = 1
            elseif is_normalized
                cumulative_maximum = 1
                cumulative_bands_scale = 1
            else
                max_count = length(displayed_values(graph.data.distribution))
                cumulative_maximum = max_count
                cumulative_bands_scale = max_count
            end

            cumulative_range = Range(;
                minimum = something(scale_axis_value(density_axis.scale, density_axis.scale.minimum), 0),
                maximum = something(
                    scale_axis_value(density_axis.scale, density_axis.scale.maximum),
                    cumulative_maximum,
                ),
            )

            set_layout_axis!(
                layout,
                "$(density_axis_letter)axis",
                density_axis;
                sides_content,
                title = prefer_data(graph.data.distribution.name, density_axis.title),
                range = cumulative_range,
            )

            if graph.configuration.distribution.values_orientation == VerticalValues
                push_vertical_bands_shapes(
                    shapes,
                    density_axis,
                    cumulative_range,
                    graph.data.cumulative_bands,
                    graph.configuration.cumulative_bands,
                    cumulative_bands_scale,
                )
            elseif graph.configuration.distribution.values_orientation == HorizontalValues
                push_horizontal_bands_shapes(
                    shapes,
                    density_axis,
                    cumulative_range,
                    graph.data.cumulative_bands,
                    graph.configuration.cumulative_bands,
                    cumulative_bands_scale,
                )
            end

        elseif graph isa DistributionsGraph
            density_axis = graph.configuration.density_axis
            _, is_normalized, is_percent = cumulative_density_flags(graph.configuration)

            distributions = graph.data.distributions[displayed_distributions(graph)]
            counts = Int32[length(displayed_values(distribution)) for distribution in distributions]
            distributions_gap = sub_graphs_gap(graph.configuration.sub_graphs)
            if distributions_gap === nothing
                n_distributions = 1
            else
                n_distributions = length(distributions)
            end

            for index in 1:n_distributions
                if is_percent
                    cumulative_maximum = 100
                elseif is_normalized
                    cumulative_maximum = 1
                elseif distributions_gap === nothing
                    cumulative_maximum = maximum(counts)
                else
                    cumulative_maximum = counts[index]
                end

                cumulative_range = Range(;
                    minimum = something(scale_axis_value(density_axis.scale, density_axis.scale.minimum), 0),
                    maximum = something(
                        scale_axis_value(density_axis.scale, density_axis.scale.maximum),
                        cumulative_maximum,
                    ),
                )

                sub_graph = SubGraph(; index, n_graphs = n_distributions, graphs_gap = distributions_gap, pixel_length)
                axis = "$(density_axis_letter)axis$(index == 1 ? "" : index)"
                set_layout_axis!(
                    layout,
                    axis,
                    density_axis;
                    sides_content,
                    title = if distributions_gap === nothing
                        prefer_data(graph.data.density_axis_title, density_axis.title)
                    else
                        nothing
                    end,
                    range = cumulative_range,
                    domain = plotly_sub_graph_domain(sub_graph),
                )
                add_sub_graph_domain_pixel_patch!(pixel_patches; axis, sub_graph)
            end

        else
            @assert false
        end

    else  # All other styles
        if graph isa DistributionGraph
            if graph.configuration.distribution.style == HistogramDistribution
                density_axis = graph.configuration.density_axis
                if density_axis.scale.minimum === nothing || density_axis.scale.maximum === nothing
                    density_range = nothing
                else
                    density_range = Range(;
                        minimum = scale_axis_value(density_axis.scale, density_axis.scale.minimum),
                        maximum = scale_axis_value(density_axis.scale, density_axis.scale.maximum),
                    )
                end
                set_layout_axis!(
                    layout,
                    "$(density_axis_letter)axis",
                    density_axis;
                    sides_content,
                    title = prefer_data(graph.data.distribution.name, density_axis.title),
                    range = density_range,
                    labels_range = something(
                        density_range,
                        histogram_density_labels_range(
                            graph.configuration,
                            length(displayed_values(graph.data.distribution)),
                        ),
                    ),
                )
            else
                set_layout_tickless_density_axis!(
                    layout,
                    "$(density_axis_letter)axis";
                    title = prefer_data(graph.data.distribution.name, graph.configuration.density_axis.title),
                    graph.configuration.density_axis.title_font,
                    sides_content,
                )
            end

        elseif graph isa DistributionsGraph
            density_axis = graph.configuration.density_axis
            is_histogram = graph.configuration.distribution.style == HistogramDistribution
            if density_axis.scale.minimum === nothing || density_axis.scale.maximum === nothing
                density_range = nothing
            else
                density_range = Range(;
                    minimum = scale_axis_value(density_axis.scale, density_axis.scale.minimum),
                    maximum = scale_axis_value(density_axis.scale, density_axis.scale.maximum),
                )
            end

            distributions = graph.data.distributions[displayed_distributions(graph)]
            n_distributions = length(distributions)
            distributions_gap = sub_graphs_gap(graph.configuration.sub_graphs)
            labels_range = something(
                density_range,
                histogram_density_labels_range(
                    graph.configuration,
                    maximum(vector_length(displayed_values(distribution)) for distribution in distributions; init = 0),
                ),
            )

            if distributions_gap === nothing
                if is_histogram
                    set_layout_axis!(
                        layout,
                        "$(density_axis_letter)axis",
                        density_axis;
                        sides_content,
                        title = prefer_data(graph.data.density_axis_title, density_axis.title),
                        range = density_range,
                        labels_range,
                    )
                else
                    set_layout_tickless_density_axis!(
                        layout,
                        "$(density_axis_letter)axis";
                        title = prefer_data(graph.data.density_axis_title, density_axis.title),
                        density_axis.title_font,
                        sides_content,
                    )
                end
            else
                for index in 1:n_distributions
                    axis = plotly_axis(density_axis_letter, index; force = true)
                    sub_graph =
                        SubGraph(; index, n_graphs = n_distributions, graphs_gap = distributions_gap, pixel_length)
                    domain = plotly_sub_graph_domain(sub_graph)
                    add_sub_graph_domain_pixel_patch!(pixel_patches; axis, sub_graph)
                    if is_histogram
                        set_layout_axis!(
                            layout,
                            axis,
                            density_axis;
                            sides_content,
                            title = nothing,
                            range = density_range,
                            labels_range,
                            domain,
                        )
                    else
                        set_layout_tickless_density_axis!(
                            layout,
                            axis;
                            title = nothing,
                            density_axis.title_font,
                            sides_content,
                            domain,
                        )
                    end
                end
            end
        else
            @assert false
        end
    end

    maybe_push_series_annotations!(layout, graph, value_axis_letter, density_axis_letter, sides_content, pixel_length)

    if has_legend
        set_layout_legend!(layout, 1; title = nothing, is_data_legend = true)
        items = legend_side_panel_items(;
            legend = plotly_legend(1),
            labels = legend_labels,
            title = nothing,
            default_order = CATEGORICAL_LEGEND_ORDER,
            sides_content,
        )
        place_side_panel!(layout, graph.configuration.figure, items; sides_content, pixel_patches)
    end
    set_layout_margins!(layout, graph.configuration.figure, sides_content)

    return layout
end

# Set the Plotly density `axis` of a distribution style which shows no density ticks (anything but a histogram), with
# its `title` (if any) in the `title_font`, and add the title to the `sides_content`. The axis only lays out the width
# of the distributions, so the user can't zoom or pan it.
function set_layout_tickless_density_axis!(
    layout::Layout,
    axis::AbstractString;
    title::Maybe{AbstractString},
    title_font::FontConfiguration,
    sides_content::SidesContent,
    domain::Maybe{AbstractVector{<:Real}} = nothing,
)::Nothing
    plotly_axis_title = plotly_title(title)
    if plotly_axis_title !== nothing
        plotly_axis_title[:standoff] = AXIS_TITLE_STANDOFF
        plotly_axis_title[:font] = plotly_font(title_font)
    end
    layout[axis] = Dict{Symbol, Any}(
        :showticklabels => false,
        :title => plotly_axis_title,
        :automargin => true,
        :domain => domain,
        :fixedrange => true,
    )
    add_labels!(
        sides_content;
        widths = Float32[],
        positions = Float32[],
        height = 0,
        screen_angle = 0,
        is_vertical_axis = startswith(axis, "y"),
        gap = 0,
        title_height = title === nothing ? 0 : text_size(title, title_font).height,
        standoff = AXIS_TITLE_STANDOFF,
    )
    return nothing
end

# The cross-series name annotations only apply to a gapped multiple-distributions graph; a single distribution graph has
# none.
function maybe_push_series_annotations!(
    ::Layout,
    ::DistributionGraph,
    ::AbstractString,
    ::AbstractString,
    ::SidesContent,
    ::Real,
)::Nothing
    return nothing
end

function maybe_push_series_annotations!(
    layout::Layout,
    graph::DistributionsGraph,
    value_axis_letter::AbstractString,
    density_axis_letter::AbstractString,
    sides_content::SidesContent,
    pixel_length::Real,
)::Nothing
    if graph.configuration.sub_graphs.separate
        push_series_annotations!(layout, graph, value_axis_letter, density_axis_letter, sides_content, pixel_length)
    end
    return nothing
end

# Add the cross-series name annotations (and the series axis title) for a gapped multiple-distributions graph. The names
# replace the per-sub-graph density axis titles: each is placed along the series axis at its sub-graph, rotated by the
# `series_axis` angle (by default parallel to the axis, as an axis title would look). The series axis title is placed
# once, centered along the whole series axis.
function push_series_annotations!(
    layout::Layout,
    graph::DistributionsGraph,
    value_axis_letter::AbstractString,
    density_axis_letter::AbstractString,
    sides_content::SidesContent,
    pixel_length::Real,
)::Nothing
    configuration = graph.configuration
    series_axis = configuration.series_axis
    distributions_names = Maybe{AbstractString}[
        distribution.name for distribution in graph.data.distributions[displayed_distributions(graph)]
    ]
    n_distributions = length(distributions_names)
    is_vertical_values = configuration.distribution.values_orientation == VerticalValues

    series_ticks_angle = series_axis.ticks_angle
    ticks_font = series_axis.ticks_font
    series_angle = series_ticks_angle === nothing ? 0 : series_ticks_angle
    screen_angle = axis_screen_ticks_angle(series_angle, !is_vertical_values)
    textangle = screen_angle != 0 ? screen_angle : nothing

    # The names go past the density tick labels (of a histogram or a cumulative distribution), which are the farthest
    # content on their side so far.
    if configuration.density_axis.show_ticks &&
       configuration.distribution.style in (HistogramDistribution, CumulativeDistribution)
        density_labels_depth = is_vertical_values ? sides_content.bottom : sides_content.left
        names_shift = -density_labels_depth
    else
        density_labels_depth = 0
        names_shift = nothing
    end

    plotly_annotations = []

    if series_axis.show_ticks
        for index in 1:n_distributions
            distribution_name = distributions_names[index]
            if distribution_name === nothing
                continue
            end
            density_ref = "$(plotly_axis(density_axis_letter, index; short = true, force = true)) domain"
            if is_vertical_values
                push!(
                    plotly_annotations,
                    Dict(
                        :text => distribution_name,
                        :font => plotly_font(ticks_font),
                        :textangle => textangle,
                        :x => 0.5,
                        :xref => density_ref,
                        :xanchor => "center",
                        :y => 0,
                        :yref => "$(value_axis_letter) domain",
                        :yanchor => "top",
                        :yshift => names_shift,
                        :showarrow => false,
                        :automargin => true,
                    ),
                )
            else
                push!(
                    plotly_annotations,
                    Dict(
                        :text => distribution_name,
                        :font => plotly_font(ticks_font),
                        :textangle => textangle,
                        :x => 0,
                        :xref => "$(value_axis_letter) domain",
                        :xanchor => "right",
                        :xshift => names_shift,
                        :y => 0.5,
                        :yref => density_ref,
                        :yanchor => "middle",
                        :showarrow => false,
                        :automargin => true,
                    ),
                )
            end
        end
    end

    series_title =
        prefer_data(graph.data.series_axis_title, prefer_data(graph.data.density_axis_title, series_axis.title))
    names_widths = Float32[]
    names_positions = Float32[]
    if series_axis.show_ticks
        for (index, name) in enumerate(distributions_names)
            if name !== nothing
                # Each name is at the middle of its distribution's sub-graph.
                domain = something(
                    plotly_sub_graph_domain(
                        SubGraph(;
                            index,
                            n_graphs = n_distributions,
                            graphs_gap = sub_graphs_gap(configuration.sub_graphs),
                            pixel_length,
                        ),
                    ),
                    [0, 1],
                )
                push!(names_widths, text_size(name, ticks_font).width)
                push!(names_positions, (domain[1] + domain[2]) / 2)
            end
        end
    end
    if isempty(names_widths)
        names_height = names_gap = 0
    else
        names_height = ticks_font.size
        names_gap = PLOTLY_ANNOTATION_PADDING
    end
    names_depth =
        names_gap + rotated_label_extent(;
            width = maximum(names_widths; init = 0.0),
            height = names_height,
            screen_angle,
            is_vertical_axis = !is_vertical_values,
        ).depth
    series_title_height = series_title === nothing ? 0 : text_size(series_title, series_axis.title_font).height
    add_labels!(
        sides_content;
        widths = names_widths,
        positions = names_positions,
        height = names_height,
        screen_angle,
        is_vertical_axis = !is_vertical_values,
        gap = density_labels_depth + names_gap,
        title_height = series_title_height,
        standoff = AXIS_TITLE_STANDOFF,
    )

    if series_title !== nothing
        # The title is a text label, placed past the names.
        names_clearance = density_labels_depth + names_depth + AXIS_TITLE_STANDOFF + series_title_height
        if is_vertical_values
            push!(
                plotly_annotations,
                Dict(
                    :text => series_title,
                    :font => plotly_font(series_axis.title_font),
                    :x => 0.5,
                    :xref => "paper",
                    :xanchor => "center",
                    :y => 0,
                    :yref => "$(value_axis_letter) domain",
                    :yanchor => "bottom",
                    :yshift => -names_clearance,
                    :showarrow => false,
                    :automargin => true,
                ),
            )
        else
            push!(
                plotly_annotations,
                Dict(
                    :text => series_title,
                    :font => plotly_font(series_axis.title_font),
                    :textangle => -90,
                    :x => 0,
                    :xref => "$(value_axis_letter) domain",
                    :xanchor => "left",
                    :xshift => -names_clearance,
                    :y => 0.5,
                    :yref => "paper",
                    :yanchor => "middle",
                    :showarrow => false,
                    :automargin => true,
                ),
            )
        end
    end

    if !isempty(plotly_annotations)
        layout["annotations"] = plotly_annotations
    end

    return nothing
end

end  # module
