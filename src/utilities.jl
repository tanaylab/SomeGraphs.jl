"""
Utility functions for defining graph kinds. `SomeGraphs` doesn't re-export them, so `using SomeGraphs` doesn't bring
them into scope. You can safely ignore these unless you are implementing a new graph kind.
"""
module Utilities

export axis_ticks_prefix
export axis_ticks_suffix
export collect_hidden_range!
export collect_range!
export configured_colors
export ConfiguredColors
export displayed_annotations
export entities_hovers
export fill_color
export final_scaled_range
export joined_hovers
export axis_screen_ticks_angle
export masked_values
export numeric_values
export plotly_axis
export plotly_axis_value
export plotly_axis_values
export plotly_figure
export plotly_layout
export plotly_legend
export place_side_panel!
export plotly_line_dash
export plotly_sub_graph_axes
export plotly_sub_graph_domain
export plotly_title
export prefer_data
export push_diagonal_bands_shapes
export push_horizontal_bands_shapes
export push_twin_log_axis_traces!
export push_vertical_bands_shapes
export range_values
export scale_axis_value
export scale_axis_values
export scale_size_values
export set_layout_axis!
export set_layout_colorscale!
export set_layout_legend!
export set_layout_margins!
export set_layout_twin_log_axis!
export shared_values_title
export SidesContent
export sizes_legend_entries
export SizesLegendEntry
export SubGraph
export text_size
export validate_colors
export validate_graph_bands
export validate_numeric_values
export validate_values

using Colors
using PlotlyBase

using ..Validations
using ..Common

import Clustering.Hclust
import NamedArrays.NamedArray
import SHA

import .Common.CACHED_COLOR_SCALES
import .Common.FREE_FIGURE_SIZE
import .Common.JULIA_COLOR_SCALES_LOCK
import .Common.SOME_GRAPHS_AXIS_LINES_KEY
import .Common.SOME_GRAPHS_PIXELS_KEY
import .Common.categorical_colors_dict
import .Common.hover_lines_texts
import .Common.is_graph_part
import .Common.is_graph_part_type
import .Common.julia_categorical_palette
import .Common.palette_segment
import .Common.visit_graph_parts
import .Validations.Maybe

include("lato_widths.jl")

# The widths of one Lato face, in font units: the advance width of each character, the kerning of each pair of adjacent
# characters which has one, and the widest advance, used for any character the face lacks.
struct LatoFace
    advance_per_character::Dict{Char, Int}
    kerning_per_pair::Dict{Tuple{Char, Char}, Int}
    widest_advance::Int

    function LatoFace(  # ONLY SEEMS UNTESTED
        advance_per_character::Dict{Char, Int},
        kerning_per_pair::Dict{Tuple{Char, Char}, Int},
    )::LatoFace
        return new(advance_per_character, kerning_per_pair, maximum(values(advance_per_character)))
    end
end

const LATO_REGULAR_FACE = LatoFace(LATO_REGULAR_ADVANCE_PER_CHARACTER, LATO_REGULAR_KERNING_PER_PAIR)
const LATO_BOLD_FACE = LatoFace(LATO_BOLD_ADVANCE_PER_CHARACTER, LATO_BOLD_KERNING_PER_PAIR)
const LATO_ITALIC_FACE = LatoFace(LATO_ITALIC_ADVANCE_PER_CHARACTER, LATO_ITALIC_KERNING_PER_PAIR)
const LATO_BOLD_ITALIC_FACE = LatoFace(LATO_BOLD_ITALIC_ADVANCE_PER_CHARACTER, LATO_BOLD_ITALIC_KERNING_PER_PAIR)

# The Lato face which draws a text in bold and/or italic.
function lato_face(; is_bold::Bool, is_italic::Bool)::LatoFace
    if is_bold && is_italic
        return LATO_BOLD_ITALIC_FACE
    elseif is_bold
        return LATO_BOLD_FACE
    elseif is_italic
        return LATO_ITALIC_FACE
    else
        return LATO_REGULAR_FACE
    end
end

# Plotly breaks a text into lines at each match of this (its `BR_TAG_ALL`). So `<br>` breaks a line but `<br/>` doesn't.
const TEXT_LINE_BREAK = r"<br(\s+.*)?>"i

# Plotly places the lines of a text this many times its font size apart.
const TEXT_LINE_HEIGHT = 1.3

# The number of lines Plotly draws of a `text`.
function n_text_lines(text::AbstractString)::Int
    if !any(==('<'), text)
        return 1
    else
        return count(TEXT_LINE_BREAK, text) + 1
    end
end

"""
    text_size(
        text::AbstractString;
        font_size::Real = 12,
        is_bold::Bool = false,
        is_italic::Bool = false,
    )::GenericSize{Float64}

The size in pixels of a `text` written in Lato (the default font) of `font_size` pixels, in bold and/or italic. The text
may have several lines, joined by `<br>`.

The width is that of the widest line. This adds the advance width of each character and the kerning of each pair of
adjacent characters, from the Lato face which Kaleido bundles. A character which is not in the face's table counts as
its widest one. Plotly's own measure of a regular text (in Kaleido) may be up to 0.6 pixels wider. A bold or italic
text's box may be a pixel wider than this width rounded up.

The height of a line is the `font_size`. Each other line adds 1.3 times that, which is Plotly's line spacing.
"""
function text_size(
    text::AbstractString;
    font_size::Real = 12,
    is_bold::Bool = false,
    is_italic::Bool = false,
)::GenericSize{Float64}
    face = lato_face(; is_bold, is_italic)
    n_lines = n_text_lines(text)
    if n_lines == 1
        width = line_width(text, face, font_size)
    else
        width = maximum(line_width(line, face, font_size) for line in split(text, TEXT_LINE_BREAK))
    end
    height = font_size * (1 + (n_lines - 1) * TEXT_LINE_HEIGHT)
    return GenericSize{Float64}(; width, height)
end

# The size in pixels of a `text` written in the `font_configuration`.
function text_size(text::AbstractString, font_configuration::FontConfiguration)::GenericSize{Float64}
    return text_size(
        text;
        font_size = font_configuration.size,
        is_bold = font_configuration.is_bold,
        is_italic = font_configuration.is_italic,
    )
end

# The width in pixels of one `line` of text written in the Lato `face` of `font_size` pixels.
function line_width(line::AbstractString, face::LatoFace, font_size::Real)::Float64
    font_units = 0
    previous_character = nothing
    for character in line
        font_units += get(face.advance_per_character, character, face.widest_advance)
        if previous_character !== nothing
            font_units += get(face.kerning_per_pair, (previous_character, character), 0)
        end
        previous_character = character
    end
    return font_units * font_size / LATO_UNITS_PER_EM
end

# The Plotly font of a `font_configuration`. Its weight and style are always given, as its size is.
function plotly_font(font_configuration::FontConfiguration)::Dict{Symbol, Any}
    return Dict{Symbol, Any}(
        :size => font_configuration.size,
        :weight => font_configuration.is_bold ? "bold" : "normal",
        :style => font_configuration.is_italic ? "italic" : "normal",
    )
end

@kwdef mutable struct ScaledPoint
    x::Float32
    y::Float32
end

"""
    validate_graph_bands(
        field::AbstractString,
        bands_configuration::BandsConfiguration,
        bands_data::BandsData,
        axis_configuration::Maybe{AxisConfiguration} = nothing,
    )::Nothing

Validate that the bands configuration and data is compatible. Assumes these are specified as the same `field` in both
the graph's data and configuration.
"""
function validate_graph_bands(
    field::AbstractString,
    bands_configuration::BandsConfiguration,
    bands_data::BandsData,
    axis_configuration::Maybe{AxisConfiguration} = nothing,
)::Nothing
    if bands_configuration.middle.line.is_filled
        if bands_configuration.low.offset === nothing && bands_data.low_offset === nothing
            throw(
                ArgumentError(
                    "graph.configuration.$(field).middle.line.is_filled" *
                    " requires graph.configuration.$(field).low.offset" *
                    " or graph.data.$(field).low_offset",
                ),
            )
        end
        if bands_configuration.high.offset === nothing && bands_data.high_offset === nothing
            throw(
                ArgumentError(
                    "graph.configuration.$(field).middle.line.is_filled" *
                    " requires graph.configuration.$(field).high.offset" *
                    " or graph.data.$(field).high_offset",
                ),
            )
        end
    end

    context = ValidationContext(["graph.configuration", field])

    for (offset_field, offset) in (
        ("low_offset", bands_data.low_offset),
        ("middle_offset", bands_data.middle_offset),
        ("high_offset", bands_data.high_offset),
    )
        validate_in(context, offset_field) do
            validate_is_finite(context, offset)
            return nothing
        end
    end

    validate_is_range(context, "low_offset", bands_data.low_offset, "middle_offset", bands_data.middle_offset)

    validate_is_range(context, "middle_offset", bands_data.middle_offset, "high_offset", bands_data.high_offset)

    validate_is_range(context, "low_offset", bands_data.low_offset, "high_offset", bands_data.high_offset)

    if axis_configuration !== nothing && axis_configuration.scale.log_base !== nothing
        validate_is_above(ValidationContext(["graph.configuration", field, "low_offset"]), bands_data.low_offset, 0)
        validate_is_above(
            ValidationContext(["graph.configuration", field, "middle_offset"]),
            bands_data.middle_offset,
            0,
        )
        validate_is_above(ValidationContext(["graph.configuration", field, "high_offset"]), bands_data.high_offset, 0)
    end

    return nothing
end

"""
    validate_colors(
        colors_data_context::ValidationContext,
        colors_data::Maybe{Union{AbstractVector{<:AbstractString}, AbstractVector{<:Real}}},
        colors_configuration_context::ValidationContext,
        colors_configuration::ColorsConfiguration,
        mask::Maybe{Union{AbstractVector{Bool},BitVector}} = nothing,
    )::Nothing
    validate_colors(
        colors_data_context::ValidationContext,
        colors_data::AbstractMatrix{<:Real},
        colors_configuration_context::ValidationContext,
        colors_configuration::ColorsConfiguration,
        mask::Nothing = nothing,
    )::Nothing

Validate that the `colors_data` from the `colors_data_context` is valid and consistent with the `colors_configuration`
from the `colors_configuration_context`. For example, if the color configuration contains a categorical color mapping,
this will validate that all the color names in the data are valid keys of this mapping.

If a `mask` is specified, do not validate colors in the data whose matching value in the mask is false. A mask is not
supported for a matrix of colors.
"""
function validate_colors(
    colors_data_context::ValidationContext,
    colors_data::Maybe{Union{AbstractVector{<:AbstractString}, AbstractVector{<:Real}}},
    colors_configuration_context::ValidationContext,
    colors_configuration::ColorsConfiguration,
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}} = nothing,
)::Nothing
    if colors_configuration.fixed isa AbstractString
        if colors_data !== nothing
            throw(
                ArgumentError(
                    "can't specify $(location(colors_data_context))\n" *
                    "for $(location(colors_configuration_context)).fixed: $(colors_configuration.fixed)",
                ),
            )
        end

        return nothing
    end

    if colors_configuration.legend.show
        if colors_data === nothing
            throw(
                ArgumentError(
                    "must specify $(location(colors_data_context))\n" *
                    "for $(location(colors_configuration_context)).legend.show",
                ),
            )
        elseif colors_data isa AbstractArray{<:AbstractString} && colors_configuration.palette === nothing
            throw(
                ArgumentError(
                    "can't specify $(location(colors_configuration_context)).legend.show\n" *
                    "for named $(location(colors_data_context))",
                ),
            )
        end
    end

    if colors_configuration.scale.minimum !== nothing ||
       colors_configuration.scale.maximum !== nothing ||
       colors_configuration.scale.log_base !== nothing ||
       colors_configuration.scale.percent
        if !(colors_data isa AbstractVector{<:Real})
            throw(
                ArgumentError(
                    "must specify numeric $(location(colors_data_context))\n" *
                    "when using any of " *
                    "$(location(colors_configuration_context)).scale.(minimum,maximum,log_base,percent)",
                ),
            )
        end

        if colors_configuration.scale.log_base !== nothing
            validate_vector_entries(colors_data_context, colors_data, mask) do _, color
                if colors_configuration.scale.minimum === nothing || color >= colors_configuration.scale.minimum
                    validate_in(
                        colors_data_context,
                        "(value + $(location(colors_configuration_context)).scale.log_regularization)",
                    ) do
                        validate_is_above(colors_data_context, color + colors_configuration.scale.log_regularization, 0)
                        return nothing
                    end
                end
            end
        end
    end

    if colors_configuration.palette === nothing
        if colors_data isa AbstractVector{<:AbstractString}
            validate_vector_entries(colors_data_context, colors_data, mask) do _, color
                return validate_is_color(colors_data_context, color)
            end
        end

    elseif colors_configuration.palette isa CategoricalColors
        if colors_data isa AbstractVector{<:AbstractString}
            palette_dict = categorical_colors_dict(colors_configuration.palette)  # NOJET

            validate_vector_entries(colors_data_context, colors_data, mask) do _, color
                if !haskey(palette_dict, color)
                    throw(
                        ArgumentError(
                            "invalid $(location(colors_data_context)): $(color)\n" *
                            "does not exist in $(location(colors_configuration_context)).palette",
                        ),
                    )
                end
            end
        elseif colors_data isa AbstractVector{<:Real}
            throw(
                ArgumentError(
                    "numeric $(location(colors_data_context))\n" *
                    "specified for categorical $(location(colors_configuration_context)).palette",
                ),
            )

        else
            @assert colors_data === nothing
            throw(
                ArgumentError(
                    "must specify (categorical) $(location(colors_data_context))\n" *
                    "for categorical $(location(colors_configuration_context)).palette",
                ),
            )
        end

    elseif colors_configuration.palette isa AutomaticColors
        if colors_data isa AbstractVector{<:Real}
            throw(
                ArgumentError(
                    "numeric $(location(colors_data_context))\n" *
                    "specified for automatic $(location(colors_configuration_context)).palette",
                ),
            )
        elseif colors_data === nothing
            throw(
                ArgumentError(
                    "must specify (categorical) $(location(colors_data_context))\n" *
                    "for automatic $(location(colors_configuration_context)).palette",
                ),
            )
        else
            @assert colors_data isa AbstractVector{<:AbstractString}
            automatic_colors = colors_configuration.palette::AutomaticColors
            if automatic_colors.empty_color === nothing
                validate_vector_entries(colors_data_context, colors_data, mask) do _, value
                    if isempty(value)
                        throw(
                            ArgumentError(
                                "empty $(location(colors_data_context))\n" *
                                "for $(location(colors_configuration_context)).palette.empty_color: nothing",
                            ),
                        )
                    end
                end
            end
        end

    elseif colors_configuration.palette isa ContinuousColors
        if colors_data isa AbstractVector{<:AbstractString}
            throw(
                ArgumentError(
                    "categorical $(location(colors_data_context))\n" *
                    "specified for continuous $(location(colors_configuration_context)).palette",
                ),
            )
        elseif colors_data === nothing
            throw(
                ArgumentError(
                    "must specify (numeric) $(location(colors_data_context))\n" *
                    "for continuous $(location(colors_configuration_context)).palette",
                ),
            )

        else
            @assert colors_data isa AbstractVector{<:Real}
        end

    else
        palette_name = colors_configuration.palette::String
        lock(JULIA_COLOR_SCALES_LOCK) do
            @assert haskey(CACHED_COLOR_SCALES, palette_name)
        end
    end

    return nothing
end

function validate_colors(
    colors_data_context::ValidationContext,
    colors_data::AbstractMatrix{<:Real},
    colors_configuration_context::ValidationContext,
    colors_configuration::ColorsConfiguration,
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}} = nothing,
)::Nothing
    @assert mask === nothing
    if colors_configuration.scale.minimum !== nothing ||
       colors_configuration.scale.maximum !== nothing ||
       colors_configuration.scale.log_base !== nothing ||
       colors_configuration.scale.percent
        if colors_configuration.scale.log_base !== nothing
            validate_matrix_entries(colors_data_context, "entries_colors", colors_data) do _, _, color
                if colors_configuration.scale.minimum === nothing || color >= colors_configuration.scale.minimum
                    validate_in(
                        colors_data_context,
                        "(value + $(location(colors_configuration_context)).scale.log_regularization)",
                    ) do
                        validate_is_above(colors_data_context, color + colors_configuration.scale.log_regularization, 0)
                        return nothing
                    end
                end
            end
        end
    end

    if colors_configuration.palette isa AbstractString
        palette_name = colors_configuration.palette::String
        lock(JULIA_COLOR_SCALES_LOCK) do
            @assert haskey(CACHED_COLOR_SCALES, palette_name)  # FLAKY TESTED
        end
    end

    return nothing
end

"""
    validate_values(
        values_data_context::ValidationContext,
        values_data::Maybe{AbstractVector{<:Real}},
        axis_configuration_context::ValidationContext,
        axis_configuration::AxisConfiguration,
    )::Nothing

Validate that the `values_data` from the `values_data_context` is valid and consistent with the `axis_configuration`
from the `axis_configuration_context`. Specifically this ensures that if a `log_base` is applied, all the values
are positive.
"""
function validate_values(
    values_data_context::ValidationContext,
    values_data::Maybe{AbstractVector{<:Real}},
    axis_configuration_context::ValidationContext,
    axis_configuration::AxisConfiguration,
)::Nothing
    if values_data !== nothing && axis_configuration.scale.log_base !== nothing
        for (index, value) in enumerate(values_data)
            validate_in(
                values_data_context,
                "([$(index)] + $(location(axis_configuration_context)).scale.log_regularization)",
            ) do
                return validate_is_above(values_data_context, value + axis_configuration.scale.log_regularization, 0)
            end
        end
    end

    return nothing
end

"""
    @kwdef mutable struct SidesContent
        least_plot_size::GenericSize{Float32}
        plot_size::GenericSize{Float32}
        left::Float32 = 0
        right::Float32 = 0
        top::Float32 = 0
        bottom::Float32 = 0
        right_names::Float32 = 0
        top_names::Float32 = 0
        title_band::Float32 = 0
    end

    SidesContent(graph::Graph; plot_size::GenericSize{Float32})

How far the content beyond the plot's area reaches on each side, in pixels. This is the tick labels, the titles of the
axes and of the figure, the titles of the annotations, and the side panel. A graph makes one of these for each pass of
its layout. Each part of the layout grows each side to the farthest it reaches. Each margin is then the content of its
side plus the configured margin (see [`set_layout_margins!`](@ref)).

The `plot_size` is the size of the plot's area in pixels which the layout pass is for. The parts of the side panel,
whose heights are fractions of the plot's height, are converted with it.

Labels on the far side of an axis (right of the plot, or above it) reach the `right_names` and the `top_names` beyond
it. The side panel is beyond the `right_names`, and the figure's title (whose band is the `title_band`) is beyond the
`top_names`, so these add to each other rather than overlap.

A label near an end of its axis may reach past that end, into the side next to it. How far it is from that end is
bounded from below by the `least_plot_size` of the plot's area. Made from a `graph`, this is the size of its smallest
plot's area. So the content doesn't depend on the figure's size, and neither do the margins.
"""
@kwdef mutable struct SidesContent
    least_plot_size::GenericSize{Float32}
    plot_size::GenericSize{Float32}
    left::Float32 = 0
    right::Float32 = 0
    top::Float32 = 0
    bottom::Float32 = 0
    right_names::Float32 = 0
    top_names::Float32 = 0
    title_band::Float32 = 0
end

function SidesContent(graph::Graph; plot_size::GenericSize{Float32})::SidesContent  # NOFLOSS
    least_plot_size = least_plot_pixel_size(graph)
    return SidesContent(;
        least_plot_size = GenericSize{Float32}(; width = least_plot_size.width, height = least_plot_size.height),
        plot_size,
    )
end

# The pixels between the figure's title and the plot's area.
const FIGURE_TITLE_GAP = 10

# How far Plotly moves the baseline of a top-anchored title down from its top, as a fraction of its font size (its
# `CAP_SHIFT`). Plotly does this only for a title of one line. Each line of a longer title gets its own position, which
# drops the shift, so the first line would reach above the title's top.
const PLOTLY_CAP_SHIFT = 0.7

"""
    plotly_layout(
        figure_configuration::FigureConfiguration;
        sides_content::SidesContent,
        title::Maybe{AbstractString},
        has_legend::Bool,
        has_hovers::Bool = false,
        shapes::Maybe{AbstractVector{Shape}} = nothing,
    )::Layout

Create a Plotly `Layout` object. If `has_legend`, the legends are shown; each is set by [`set_layout_legend!`](@ref).

The `title` (if any) is drawn below the top of the figure, separated from it by the top margin (see
[`MarginsConfiguration`](@ref SomeGraphs.SomeGraphsSchema.MarginsConfiguration)). It may have several lines, joined by
`<br>`. It is added to the `sides_content`. The margins themselves are set by [`set_layout_margins!`](@ref).
"""
function plotly_layout(
    figure_configuration::FigureConfiguration;
    sides_content::SidesContent,
    title::Maybe{AbstractString},
    has_legend::Bool,
    has_hovers::Bool = false,
    shapes::Maybe{AbstractVector{Shape}} = nothing,
)::Layout
    plotly_figure_title = plotly_title(title)
    if plotly_figure_title !== nothing
        plotly_figure_title[:yref] = "container"
        plotly_figure_title[:y] = 1
        plotly_figure_title[:yanchor] = "top"
        title_font = figure_configuration.title_font
        if n_text_lines(title::AbstractString) == 1
            plotly_figure_title[:pad] = Dict(:t => figure_configuration.margins.top)
        else
            # Shift the title down the way Plotly shifts a title of one line (see `PLOTLY_CAP_SHIFT`).
            plotly_figure_title[:pad] =
                Dict(:t => figure_configuration.margins.top + PLOTLY_CAP_SHIFT * title_font.size)
        end
        plotly_figure_title[:font] = plotly_font(title_font)
        sides_content.title_band = text_size(title::AbstractString, title_font).height + FIGURE_TITLE_GAP
    end

    layout = Core.invokelatest(
        Layout;
        title = plotly_figure_title,
        showlegend = has_legend,
        legend_tracegroupgap = 0,
        hoverlabel_align = has_hovers ? "left" : nothing,
        shapes,
        # An empty template, because we style the graph ourselves. Without one, PlotlyBase fills in whatever
        # `PlotlyBase.templates.default` happens to be, which is global state that would change what we emit.
        template = Template(),
        # The sizes of the texts are measured in Lato (see `lato_widths.jl`).
        font_family = "Lato, sans-serif",
        width = figure_configuration.size.width,
        height = figure_configuration.size.height,
        plot_bgcolor = figure_configuration.background_color,
        paper_bgcolor = figure_configuration.paper_color,
    )::Layout{Dict{Symbol, Any}}

    # The margins are exactly as computed (see `set_layout_margins!`), so the plot's area is known. They replace
    # PlotlyBase's default margins, a `Dict` of integers, into which `false` would be converted to 0, which isn't a
    # boolean for Plotly. Indexing the layout would merge them into those, so they are set in its fields.
    layout.fields[:margin] = Dict{Symbol, Any}(
        :l => figure_configuration.margins.left,
        :r => figure_configuration.margins.right,
        :t => figure_configuration.margins.top,
        :b => figure_configuration.margins.bottom,
        :autoexpand => false,
    )
    return layout
end

"""
    plotly_legend(index::Integer)::String

The name of the Plotly legend of an `index`: `legend` for 1, and `legend2`, `legend3`, etc. for the rest. A trace is
shown in a legend by giving this name as its `legend`.
"""
function plotly_legend(index::Integer)::String
    return index == 1 ? "legend" : "legend$(index)"
end

"""
    set_layout_legend!(
        layout::Layout,
        index::Integer;
        title::Maybe{AbstractString},
        is_data_legend::Bool,
    )::Nothing

Set the Plotly legend of an `index` (see [`plotly_legend`](@ref)) in a `layout`, with its `title`. Its place is set by
[`place_side_panel!`](@ref).

The entries of a data legend stand for traces of data (e.g. the points of a category, or a line). A click on an entry
hides or shows them, and a double click shows only them. The entries of any other legend are symbols (e.g. of the
colors of an annotation, or of sizes), which draw no data, so that legend takes no clicks.
"""
function set_layout_legend!(layout::Layout, index::Integer; title::Maybe{AbstractString}, is_data_legend::Bool)::Nothing
    legend = Dict{Symbol, Any}(:title => plotly_title(title), :tracegroupgap => 0)
    if is_data_legend
        legend[:itemdoubleclick] = "toggleothers"
    else
        legend[:itemclick] = false
        legend[:itemdoubleclick] = false
        legend[:titleclick] = false
    end
    layout[plotly_legend(index)] = legend
    return nothing
end

"""
    axis_screen_ticks_angle(ticks_angle::Nothing, is_vertical_axis::Bool)::Real
    axis_screen_ticks_angle(ticks_angle::Real, is_vertical_axis::Bool)::Real

Convert the axis-relative `ticks_angle` (0 = parallel to the axis, 90 or -90 = perpendicular) to the screen angle used
by Plotly's `tickangle` (0 = horizontal). A vertical axis is parallel when standing the text up (bottom-to-top, -90). A
`nothing` angle keeps the labels horizontal, the readable orientation for numbers regardless of the axis direction.

The screen angle is always between -90 and 90, so the text is never upside down. A label of a vertical axis at a
negative `ticks_angle` lies on the same line it would at `ticks_angle - 90`, but reads the other way.
"""
function axis_screen_ticks_angle(::Nothing, ::Bool)::Real
    return 0
end

function axis_screen_ticks_angle(ticks_angle::Real, is_vertical_axis::Bool)::Real
    if !is_vertical_axis
        return ticks_angle
    elseif ticks_angle < 0
        return ticks_angle + 90
    else
        return ticks_angle - 90
    end
end

# How far Plotly draws tick labels of 12 pixels from a horizontal (x) or a vertical (y) axis, in pixels. In Kaleido's
# renders, their ink started 3 to 7 pixels below an x axis, and ended 1 to 5 pixels left of a y axis. A label's box is
# as tall as its font size.
const PLOTLY_X_TICK_LABELS_GAP = 7
const PLOTLY_Y_TICK_LABELS_GAP = 5

# How far Plotly draws tick labels of `font_size` pixels from an axis, in pixels. Below a horizontal axis this grows
# with the font size; left of a vertical axis it doesn't (measured from 8 to 24 pixels).
function tick_labels_gap(; font_size::Integer, is_vertical_axis::Bool)::Float32
    if is_vertical_axis
        return PLOTLY_Y_TICK_LABELS_GAP
    else
        return PLOTLY_X_TICK_LABELS_GAP * font_size / 12
    end
end

# How far the text of a Plotly annotation is from its anchor, in pixels: its default `borderpad` plus `borderwidth`
# (1 each in Plotly 4.1.1).
const PLOTLY_ANNOTATION_PADDING = 2

# The pixels between an axis' tick labels and its title.
const AXIS_TITLE_STANDOFF = 10

"""
    set_layout_axis!(
        layout::Layout,
        axis::Maybe{AbstractString},
        axis_configuration::AxisConfiguration;
        sides_content::SidesContent,
        title::Maybe{AbstractString} = nothing,
        range::Maybe{Range} = nothing,
        labels_range::Maybe{Range} = range,
        ticks_labels::Maybe{AbstractVector{<:AbstractString}} = nothing,
        ticks_values::Maybe{AbstractVector{<:Real}} = nothing,
        domain::Maybe{AbstractVector{<:Real}} = nothing,
        is_tick_axis::Bool = true,
        is_reversed::Bool = false,
        is_plotly_log::Bool = false,
        line_place::Maybe{@NamedTuple{fraction::Float32, least_offset::Float32, value::Float32}} = nothing,
        is_far_side::Bool = false,
        is_fixed_range::Bool = false,
    )::Nothing

Add a Plotly `axis` in a `layout` using the `axis_configuration`. The `axis` is the name given by [`plotly_axis`](@ref),
which must not be `nothing`. If `is_reversed`, the axis runs backwards (right to
left, or top to bottom), which is how the left (or lower) side of a mirrored bars graph grows away from the axis it
shares with the other side.

The `ticks_values` and `ticks_labels` (if any) give explicit ticks. Unless `is_tick_axis`, no ticks are shown at all.
No zero line is drawn.

If `line_place` is given, the line of the axis is drawn across the plot at its `fraction` of it (see
[`AxisPosition`](@ref SomeGraphs.SomeGraphsSchema.AxisPosition)), with the ticks and labels on it. It is at least
`least_offset` pixels from the plot's edge, which the margins use. The title then stays at the edge of the plot, as a
text label of our own, since Plotly moves an axis' title with its line.

If `is_far_side`, the axis is on the far side of the plot: right of it for a vertical axis, above it for a horizontal
one (see [`SidesContent`](@ref)).

If `is_fixed_range`, the user can't zoom or pan the axis. This is for an axis which only lays out a part of the graph
(e.g. the length of the bars of an annotation, or the height of a dendogram).

If `is_plotly_log`, a `Log10Base` axis is a Plotly log axis, which picks its own ticks for the real (not log) values.
The coordinates on such an axis must be given by [`plotly_axis_values`](@ref). The `range` is still the scaled (log)
range.

The axis' tick labels and title are added to the `sides_content`, which the margins are computed from. The labels are
the `ticks_labels`, or else the widest Plotly could pick for the `labels_range`. This is the `range` by default. When
Plotly picks the range itself (no `range`), it must be given as the widest range Plotly may pick. Plotly draws the title
just beyond the labels.
"""
function set_layout_axis!(
    layout::Layout,
    axis::Maybe{AbstractString},
    axis_configuration::AxisConfiguration;
    sides_content::SidesContent,
    title::Maybe{AbstractString} = nothing,
    range::Maybe{Range} = nothing,
    labels_range::Maybe{Range} = range,
    ticks_labels::Maybe{AbstractVector{<:AbstractString}} = nothing,
    ticks_values::Maybe{AbstractVector{<:Real}} = nothing,
    domain::Maybe{AbstractVector{<:Real}} = nothing,
    is_tick_axis::Bool = true,
    is_reversed::Bool = false,
    is_plotly_log::Bool = false,
    line_place::Maybe{@NamedTuple{fraction::Float32, least_offset::Float32, value::Float32}} = nothing,
    is_far_side::Bool = false,
    is_fixed_range::Bool = false,
)::Nothing
    @assert axis !== nothing
    show_ticks = is_tick_axis && axis_configuration.show_ticks
    is_log_axis = is_plotly_log && axis_configuration.scale.log_base === Log10Base
    is_vertical_axis = startswith(axis, "y")
    screen_ticks_angle = axis_screen_ticks_angle(axis_configuration.ticks_angle, is_vertical_axis)
    ticks_font = axis_configuration.ticks_font

    if show_ticks
        if ticks_labels !== nothing
            # Plotly shows the labels only at their values, and the range places these.
            @assert ticks_values !== nothing && labels_range !== nothing && labels_range.maximum > labels_range.minimum
            labels_widths = Float32[text_size(label, ticks_font).width for label in ticks_labels]
            labels_positions =
                Float32.((ticks_values .- labels_range.minimum) ./ (labels_range.maximum - labels_range.minimum))
        else
            @assert labels_range !== nothing
            labels_widths, labels_positions =
                axis_ticks_candidates(axis_configuration.scale, labels_range; font = ticks_font)
        end
        if is_reversed
            labels_positions = 1 .- labels_positions
        end
        domain_start, domain_end = domain === nothing ? (0.0f0, 1.0f0) : (Float32(domain[1]), Float32(domain[2]))
        labels_positions = domain_start .+ labels_positions .* (domain_end - domain_start)
        labels_height = ticks_font.size
        labels_gap = tick_labels_gap(; font_size = ticks_font.size, is_vertical_axis)
    else
        labels_widths = labels_positions = Float32[]
        labels_height = labels_gap = 0
    end
    line_offset = line_place === nothing ? 0 : line_place.least_offset
    labels_depth = add_labels!(
        sides_content;
        widths = labels_widths,
        positions = labels_positions,
        height = labels_height,
        screen_angle = screen_ticks_angle,
        is_vertical_axis,
        gap = labels_gap,
        title_height = title === nothing ? 0 : text_size(title, axis_configuration.title_font).height,
        standoff = AXIS_TITLE_STANDOFF,
        line_offset,
        is_far_side,
    )

    if line_place === nothing
        plotly_axis_title = plotly_title(title)
        if plotly_axis_title !== nothing
            plotly_axis_title[:standoff] = AXIS_TITLE_STANDOFF
            plotly_axis_title[:font] = plotly_font(axis_configuration.title_font)
        end
    else
        plotly_axis_title = nothing
        if title !== nothing
            push_edge_axis_title!(
                layout;
                axis,
                title,
                font = axis_configuration.title_font,
                domain,
                is_vertical_axis,
                shift = labels_depth + AXIS_TITLE_STANDOFF,
            )
        end
    end

    # Plotly runs an axis backwards when its range is given in descending order.
    layout[axis] = Dict(
        :title => plotly_axis_title,
        :automargin => true,
        :type => is_log_axis ? "log" : nothing,
        :range => if range === nothing
            nothing
        elseif is_reversed
            [range.maximum, range.minimum]
        else
            [range.minimum, range.maximum]  # NOJET
        end,
        :showgrid => axis_configuration.show_grid,
        :gridcolor => axis_configuration.show_grid ? axis_configuration.grid_color : nothing,
        :showticklabels => show_ticks,
        :tickprefix => (show_ticks && !is_log_axis) ? axis_ticks_prefix(axis_configuration.scale) : nothing,
        :ticksuffix => show_ticks ? axis_ticks_suffix(axis_configuration.scale) : nothing,
        :exponentformat => (show_ticks && is_log_axis) ? "SI" : nothing,
        :tickformat => (show_ticks && !is_log_axis) ? axis_ticks_format(axis_configuration.scale) : nothing,
        :labelalias => (show_ticks && is_log_axis) ? log_axis_ticks_aliases(axis_configuration.scale) : nothing,
        :tickvals => show_ticks ? ticks_values : nothing,
        :ticktext => show_ticks ? ticks_labels : nothing,
        :tickangle => (show_ticks && screen_ticks_angle != 0) ? screen_ticks_angle : nothing,
        :tickfont => show_ticks ? plotly_font(ticks_font) : nothing,
        :zeroline => false,
        :domain => domain,
        :anchor => line_place === nothing ? nothing : "free",
        :position => line_place === nothing ? nothing : line_place.fraction,
        :showline => line_place === nothing ? nothing : true,
        :side => is_far_side ? (is_vertical_axis ? "right" : "top") : nothing,
        :fixedrange => is_fixed_range ? true : nothing,
    )
    return nothing
end

# Add the `title` of an `axis` to the `layout` as a text label in the `font` at the edge of the plot, `shift` pixels
# beyond it, centered along the axis' `domain`. The label is named after the axis (e.g. `xaxis title`), so it can be
# found again.
function push_edge_axis_title!(
    layout::Layout;
    axis::AbstractString,
    title::AbstractString,
    font::FontConfiguration,
    domain::Maybe{AbstractVector{<:Real}},
    is_vertical_axis::Bool,
    shift::Real,
)::Nothing
    center = domain === nothing ? 0.5 : (domain[1] + domain[2]) / 2
    if !haskey(layout, :annotations)
        layout[:annotations] = []
    end
    push!(
        layout[:annotations],
        Dict{Symbol, Any}(
            :name => "$(axis) title",
            :text => title,
            :font => plotly_font(font),
            :textangle => is_vertical_axis ? -90 : nothing,
            :x => is_vertical_axis ? 0 : center,
            :y => is_vertical_axis ? center : 0,
            :xanchor => is_vertical_axis ? "right" : "center",
            :yanchor => is_vertical_axis ? "middle" : "top",
            :xshift => is_vertical_axis ? -shift : nothing,
            :yshift => is_vertical_axis ? nothing : -shift,
            :xref => "paper",
            :yref => "paper",
            :showarrow => false,
        ),
    )
    return nothing
end

"""
    set_layout_twin_log_axis!(;
        layout::Layout,
        letter::AbstractString,
        twin_index::Integer,
        axis_configuration::AxisConfiguration,
        title::Maybe{AbstractString},
        range::Range,
        sides_content::SidesContent,
    )::Nothing

Add the 1st Plotly `letter` axis in a `layout` for a `Log10Base` `axis_configuration`, for traces that must be given
the scaled (log) values. This is needed when Plotly computes something from the values (such as a histogram), since it
would compute it from the real values on a Plotly log axis.

The 1st axis is a hidden linear axis, which the traces use. A twin Plotly log axis (at the `twin_index`) is drawn over
it, with the same range, so it shows the ticks of the real values. Plotly only draws it where a trace uses it (see
[`push_twin_log_axis_traces!`](@ref)). The twin axis' labels and title are added to the `sides_content` (see
[`set_layout_axis!`](@ref)).
"""
function set_layout_twin_log_axis!(;
    layout::Layout,
    letter::AbstractString,
    twin_index::Integer,
    axis_configuration::AxisConfiguration,
    title::Maybe{AbstractString},
    range::Range,
    sides_content::SidesContent,
)::Nothing
    @assert axis_configuration.scale.log_base === Log10Base
    @assert letter in ("x", "y")

    axis = plotly_axis(letter, 1)
    set_layout_axis!(layout, axis, axis_configuration; sides_content, range, is_tick_axis = false)  # NOJET
    layout[axis][:showgrid] = false
    layout[axis][:gridcolor] = nothing

    twin_axis = plotly_axis(letter, twin_index)
    set_layout_axis!(layout, twin_axis, axis_configuration; sides_content, title, range, is_plotly_log = true)
    layout[twin_axis][:overlaying] = letter
    # Plotly gives an overlaying axis the ticks of the axis it overlays, unless told to pick its own.
    layout[twin_axis][:tickmode] = "auto"
    layout[twin_axis][:side] = letter == "x" ? "bottom" : "left"
    return nothing
end

"""
    push_twin_log_axis_traces!(
        traces::AbstractVector{GenericTrace};
        letter::AbstractString,
        twin_index::Integer,
        n_cross_axes::Integer = 1,
    )::Nothing

Push to the `traces` an empty trace on the twin Plotly log axis (see [`set_layout_twin_log_axis!`](@ref)) for each of
the `n_cross_axes` of the other letter, since Plotly only draws an axis (and its grid) in the sub-graphs where a trace
uses it.
"""
function push_twin_log_axis_traces!(
    traces::AbstractVector{GenericTrace};
    letter::AbstractString,
    twin_index::Integer,
    n_cross_axes::Integer = 1,
)::Nothing
    @assert letter in ("x", "y")
    other_letter = letter == "x" ? "y" : "x"
    for cross_axis_index in 1:n_cross_axes
        push!(
            traces,
            Core.invokelatest(
                scatter;
                x = Float32[],
                y = Float32[],
                Symbol("$(letter)axis") => plotly_axis(letter, twin_index; short = true),
                Symbol("$(other_letter)axis") =>
                    plotly_axis(other_letter, cross_axis_index; short = true, force = true),
                hoverinfo = "skip",
                showlegend = false,
                uid = trace_uid("Twin $(letter) log axis", cross_axis_index, nothing),
            )::GenericTrace{Dict{Symbol, Any}},
        )
    end

    return nothing
end

"""
    plotly_axis(
        prefix::AbstractString,
        index::Maybe{Integer};
        short::Bool = false,
        force::Bool = false,
    )::Maybe{AbstractString}

Return the Plotly axis name for a given index. If `short` just use the `prefix`, otherwise add `axis`. If `force` give a
result even for the 1st (typically implicit, unnamed) axis.
"""
function plotly_axis(
    prefix::AbstractString,
    index::Int;
    short::Bool = false,
    force::Bool = false,
)::Maybe{AbstractString}
    if index == 1
        if short
            if force
                return prefix
            else
                return nothing
            end
        else
            return "$(prefix)axis"
        end
    else
        if short
            return "$(prefix)$(index)"
        else
            return "$(prefix)axis$(index)"
        end
    end
end

function plotly_axis(prefix::AbstractString, ::Nothing; short::Bool = false, force::Bool = false)::Maybe{AbstractString}
    if force
        return plotly_axis(prefix, 1; short, force)
    else
        return nothing
    end
end

# What `SOME_GRAPHS_SCRIPT` needs to keep the pixel sizes of a scripted figure exact when a browser draws it at another
# size than its layout was built for. Each patch sets a field of the figure to `base + rate * scalar`, and each scalar
# is computed from the plot's size as drawn (see `add_pixel_scalar!`). They are written into the layout's `meta`.
@kwdef struct PixelPatches
    scalars::Dict{String, Dict{String, Any}} = Dict{String, Dict{String, Any}}()
    patches::Vector{Dict{String, Any}} = Dict{String, Any}[]
end

# A part of the side panel (a legend or a color bar), before it is placed: its `width` in pixels, its `height` as a
# fraction of the plot's height, the (1-based) `column` it is pinned to (if any), and its `order` in its column (from
# the top; ties keep the order of the parts). The `pixel_height` (if any) is the pixels of a legend whose `height` is
# that of its entries, which Plotly draws at this many pixels whatever the plot's height. A part which
# `is_continuation` holds the entries of a legend which continue from the previous column. It is at the top of its
# column, and its column comes right after the previous one.
@kwdef struct SidePanelPart
    width::Float32
    height::Float32
    pixel_height::Maybe{Float32} = nothing
    column::Maybe{Int} = nothing
    order::Float32
    is_continuation::Bool = false
end

# Something to place in the side panel: the Plotly `legend` of this name, or the color bar of the Plotly `color_axis`
# of this name, with its `title` (if any), and its `part` for packing it. A legend's entries are in the `font` and its
# title is in the `title_font` (a color bar's fonts are set with it). A legend's item has the `labels` of all its
# entries. A legend split into columns has an item per column, each with the `n_entries` of its column.
@kwdef struct SidePanelItem
    part::SidePanelPart
    legend::Maybe{String} = nothing
    color_axis::Maybe{String} = nothing
    title::Maybe{String}
    font::FontConfiguration = FontConfiguration(; size = 12)
    title_font::FontConfiguration = FontConfiguration(; size = 14)
    labels::Vector{String} = String[]
    n_entries::Int = 0
end

"""
    set_layout_colorscale!(;
        layout::Layout,
        colors_scale_index::Integer,
        colors_configuration::ColorsConfiguration,
        scaled_colors_palette::Maybe{AbstractVector{<:Tuple{Real, AbstractString}}},
        range::Maybe{Range} = nothing,
        ticks_range::Maybe{Range} = range,
        title::Maybe{AbstractString},
        show_scale::Bool,
        side_panel_items::AbstractVector{SidePanelItem},
        sides_content::SidesContent,
    )::Nothing

Set a `colorscale` in a Plotly `layout`, as specified by a `colors_configuration`. A shown scale is a color bar, which
is pushed to the `side_panel_items` to be placed by [`place_side_panel!`](@ref).

A Plotly color bar shows the ticks of its (scaled) values. For a `Log10Base` scale these are the log values, so a shown
`Log10Base` scale gets its own ticks instead, which show the real values. They are chosen in the `ticks_range`, which
must be given, the way Plotly chooses the ticks of a log axis.

A color bar's length is a fraction of the plot's area, so its ticks depend on the plot's height. This height is the
`plot_size` of the `sides_content`.
"""
function set_layout_colorscale!(;
    layout::Layout,
    colors_scale_index::Integer,
    colors_configuration::ColorsConfiguration,
    scaled_colors_palette::Maybe{AbstractVector{<:Tuple{Real, AbstractString}}},
    range::Maybe{Range} = nothing,
    ticks_range::Maybe{Range} = range,
    title::Maybe{AbstractString},
    show_scale::Bool,
    side_panel_items::AbstractVector{SidePanelItem},
    sides_content::SidesContent,
)::Nothing
    if colors_configuration.palette isa CategoricalColors
        @assert false

    elseif colors_configuration.palette isa AbstractString
        @assert scaled_colors_palette === nothing
        palette_name = colors_configuration.palette::String
        colorscale = lock(JULIA_COLOR_SCALES_LOCK) do
            return CACHED_COLOR_SCALES[palette_name]
        end

    elseif colors_configuration.palette isa ContinuousColors
        @assert scaled_colors_palette !== nothing
        colorscale = scaled_colors_palette

    else
        @assert colors_configuration.palette === nothing
        @assert scaled_colors_palette === nothing
        colorscale = nothing
    end

    color_axis = plotly_axis("color", colors_scale_index)
    colorbar = nothing
    if show_scale
        @assert ticks_range !== nothing
        legend_configuration = colors_configuration.legend
        plotly_colorbar_title = plotly_title(title)
        if plotly_colorbar_title !== nothing
            plotly_colorbar_title[:font] = plotly_font(legend_configuration.title_font)
        end
        colorbar =
            Dict{Symbol, Any}(:title => plotly_colorbar_title, :tickfont => plotly_font(legend_configuration.font))
        if colors_configuration.scale.log_base === Log10Base
            ticks_values, ticks_labels = log10_plotly_ticks(
                ticks_range,
                colors_scale_n_ticks(colors_configuration, sides_content);
                ticks_digits = colors_configuration.scale.ticks_digits,
                font_size = legend_configuration.font.size,
            )
            ticks_suffix = axis_ticks_suffix(colors_configuration.scale)
            colorbar[:tickmode] = "array"
            colorbar[:tickvals] = ticks_values
            # The digits between the powers of 10 stay bare, so a small "2" doesn't read as "2%".
            colorbar[:ticktext] = String[
                ticks_suffix === nothing || is_minor_log_tick_label(label) ? label : label * ticks_suffix for
                label in ticks_labels
            ]
        else
            colorbar[:tickprefix] = axis_ticks_prefix(colors_configuration.scale)
            colorbar[:ticksuffix] = axis_ticks_suffix(colors_configuration.scale)
            colorbar[:tickformat] = axis_ticks_format(colors_configuration.scale)
        end
        push!(
            side_panel_items,
            colors_scale_side_panel_item(; color_axis, colors_configuration, ticks_range, title, sides_content),
        )
    end

    layout[color_axis] = Dict{Symbol, Any}(
        :showscale => show_scale,
        :colorscale => colorscale,
        :cmin => range === nothing ? nothing : range.minimum,
        :cmax => range === nothing ? nothing : range.maximum,
        :colorbar => colorbar,
    )

    return nothing
end

# Plotly aims at a tick per this many pixels along a vertical axis.
const PLOTLY_VERTICAL_PIXELS_PER_TICK = 40

# The ticks of a `Log10Base` scale whose (log) values are in the `scaled_range`, when Plotly aims at `n_ticks` ticks:
# the log values of the ticks, and their labels, which show the real values (with SI suffixes). They are chosen the way
# plotly.js 4.1.1 chooses the ticks of a log axis (`calcTicks` and `autoTicks`), from the same candidates as the legend
# of sizes. We give these ticks to the color bar of a `Log10Base` color scale. With `ticks_digits`, the powers of 10
# which Plotly labels without an SI prefix show these digits (see `log_axis_ticks_aliases`). The labels are `font_size`
# pixels.
function log10_plotly_ticks(
    scaled_range::Range,
    n_ticks::Real;
    ticks_digits::Maybe{Integer} = nothing,
    font_size::Integer,
)::Tuple{Vector{Float64}, Vector{String}}
    scaled_minimum = scaled_range.minimum
    scaled_maximum = scaled_range.maximum
    decades = scaled_maximum - scaled_minimum
    rough_step = decades / Float64(n_ticks)  # In `Float64` like Plotly, which matters at the thresholds.
    are_digits = false

    if decades == 0
        chosen = [(Float64(scaled_minimum), single_value_places(exp10(scaled_minimum)))]

    elseif rough_step > 0.7
        # Every k-th power of 10. The candidates are the digits, then 1, 2 and 5, then every power, every 2nd, etc.
        candidates = log10_candidates(scaled_minimum, scaled_maximum)
        chosen = candidates[min(2 + ceil(Int, rough_step), length(candidates))]

    elseif decades < 1
        # Linear steps of the real values, of 2, 5 or 10 times a power of 10 (rounding up, as Plotly's `roundUp`).
        linear_minimum = exp10(scaled_minimum)
        linear_maximum = exp10(scaled_maximum)
        rough_linear_step = (linear_maximum - linear_minimum) / (1.5 * n_ticks)
        power = floor(Int, log10(rough_linear_step))
        multiplier = rough_linear_step / exp10(power)
        step = (multiplier < 2 ? 2 : multiplier < 5 ? 5 : 10) * exp10(power)
        places = max(0, -floor(Int, log10(step)))
        first_index = ceil(Int, linear_minimum / step - 1e-9)
        last_index = floor(Int, linear_maximum / step + 1e-9)
        chosen = Tuple{Float64, Int}[(log10(index * step), places) for index in first_index:last_index]

    else
        # Every digit, or only 1, 2 and 5, in each decade.
        chosen = log10_candidates(scaled_minimum, scaled_maximum)[rough_step > 0.3 ? 2 : 1]
        are_digits = true
    end

    scale_configuration = ScaleConfiguration(; log_base = Log10Base)
    ticks_values = Float64[scaled_value for (scaled_value, _) in chosen]
    ticks_labels = String[]
    for (scaled_value, places) in chosen
        # As Plotly does, digits other than the powers of 10 are labeled by just the digit, in a smaller font.
        exponent = round(Int, scaled_value)
        if are_digits && mod(scaled_value + 0.01, 1) >= 0.1
            digit = round(Int, exp10(mod(scaled_value, 1)))
            push!(ticks_labels, minor_log_tick_label(digit; font_size))
        elseif ticks_digits !== nothing &&
               abs(scaled_value - exponent) < 1e-6 &&
               exponent in PLAIN_LOG_TICKS_EXPONENTS &&
               exponent >= -ticks_digits
            push!(ticks_labels, decimal_text(exp10(exponent), ticks_digits))
        else
            push!(ticks_labels, scale_value_label(scale_configuration, exp10(scaled_value), places))
        end
    end
    return (ticks_values, ticks_labels)
end

# The font size of the labels of the digits between the powers of 10 on a log axis whose other labels are `font_size`
# pixels (75% of it, as Plotly draws them).
function minor_log_tick_font_size(font_size::Integer)::Int
    return round(Int, 3 * font_size / 4)
end

# The text after the label of a digit between the powers of 10 on a log axis. The text before it gives its font size.
const MINOR_LOG_TICK_SUFFIX = "</span>"

# The label of a `digit` between the powers of 10 on a log axis whose other labels are `font_size` pixels.
function minor_log_tick_label(digit::Integer; font_size::Integer)::String
    return "<span style=\"font-size:$(minor_log_tick_font_size(font_size))px\">$(digit)$(MINOR_LOG_TICK_SUFFIX)"
end

# Whether a tick `label` is of a digit between the powers of 10 on a log axis (see `minor_log_tick_label`).
function is_minor_log_tick_label(label::AbstractString)::Bool
    return endswith(label, MINOR_LOG_TICK_SUFFIX)
end

# The width in pixels of a tick label in the `font`, at its own font size (a digit between the powers of 10 on a log
# axis is smaller).
function tick_label_pixel_width(label::AbstractString; font::FontConfiguration)::Float64
    if is_minor_log_tick_label(label)
        digit = chop(label; tail = length(MINOR_LOG_TICK_SUFFIX))[end:end]
        return text_size(
            digit;
            font_size = minor_log_tick_font_size(font.size),
            is_bold = font.is_bold,
            is_italic = font.is_italic,
        ).width
    else
        return text_size(label, font).width
    end
end

# Where a part of the side panel is placed: its (1-based) `column`, the `x_offset` in pixels from the plot's right edge
# to its left edge, and the paper `y_top` fraction of its top. The `n_parts_above` it in its column each add a vertical
# gap above it, and the `pixels_above` are the `pixel_height`s of those which have one.
@kwdef struct SidePanelPlace
    column::Int
    x_offset::Float32
    y_top::Float32
    n_parts_above::Int
    pixels_above::Float32
end

# The most parts of the side panel for which every split of them into columns is searched.
const SIDE_PANEL_EXACT_PARTS = 12

# How much floating point noise is ignored when comparing layouts and heights. This is below `Float32`'s resolution, so
# the packing computes its rankings and heights as `Float64` (scalars, which allocate nothing).
const SIDE_PANEL_EPSILON = 1e-9

# Pack the `parts` of the side panel into columns, and return the place of each part (in the same order) and the width
# of the whole panel in pixels. Each non-empty column takes the `horizontal_gap` (pixels) and the width of its widest
# part; an empty column (left by the pins) takes no space. The parts of a column, with the `vertical_gap` (a fraction of
# the plot's height) between them, fit in its height (unless pinned there). They are placed from the top, by their
# `order`. The columns without pinned parts are placed from the left by the smallest `order` of their parts. A part
# which continues a legend is at the top of its column, and its column comes right after the previous column of the
# legend. A column holds at most one such part. The split
# into columns has the least total wasted area (the narrowest panel), then the least sum of squared waste per column
# (the most even), then the fewest columns. It is found by searching every split, unless there are too many parts, and
# then by placing the tallest parts first, each in the first column with room.
function pack_side_panel_parts(
    parts::AbstractVector{SidePanelPart};
    horizontal_gap::Real,
    vertical_gap::Real,
)::Tuple{Vector{SidePanelPlace}, Float64}
    if isempty(parts)
        return (SidePanelPlace[], 0.0)
    end

    if length(parts) <= SIDE_PANEL_EXACT_PARTS
        column_per_part = best_side_panel_columns(parts, vertical_gap)  # NOJET
    else
        column_per_part = first_fit_side_panel_columns(parts, vertical_gap)
    end

    order_side_panel_columns!(column_per_part, parts)
    return side_panel_places(parts, column_per_part, horizontal_gap, vertical_gap)
end

# Order the columns which hold no pinned part from left to right by the smallest `order` of their parts (ties by their
# first part). A column holding a part which continues a legend is ordered by that part instead, so it comes right
# after the previous column of the legend. They take the places of these columns between the pinned ones.
function order_side_panel_columns!(
    column_per_part::AbstractVector{C},
    parts::AbstractVector{SidePanelPart},
)::Nothing where {C <: Integer}
    pinned_columns = Set{Int}(part.column::Int for part in parts if part.column !== nothing)
    free_columns = sort(C[column for column in unique(column_per_part) if !(column in pinned_columns)])
    keys_of_free_columns = Tuple{Float32, Int}[
        side_panel_column_key(parts, findall(==(column), column_per_part)) for column in free_columns
    ]
    ordered_free_columns = free_columns[sortperm(keys_of_free_columns)]
    new_column_per_old_column = Dict(zip(ordered_free_columns, free_columns))
    column_per_part .= C[get(new_column_per_old_column, column, column) for column in column_per_part]
    return nothing
end

# The key ordering a column holding the parts of these `part_indices` (in increasing order): the `order` and index of
# its part which continues a legend (if any), or else the smallest `order` of its parts and the index of its first one.
function side_panel_column_key(
    parts::AbstractVector{SidePanelPart},
    part_indices::AbstractVector{<:Integer},
)::Tuple{Float32, Int}
    continuation_position = findfirst(index -> parts[index].is_continuation, part_indices)
    if continuation_position === nothing
        return (minimum(parts[index].order for index in part_indices), part_indices[1])
    else
        part_index = part_indices[continuation_position]
        return (parts[part_index].order, part_index)
    end
end

# The columns of the pinned parts (and zero for the others), and how many columns they take.
function pinned_side_panel_columns(parts::AbstractVector{SidePanelPart})::Tuple{Vector{Int32}, Int}
    column_per_part = Int32[part.column === nothing ? 0 : part.column for part in parts]
    return (column_per_part, maximum(column_per_part))
end

# The height of a column holding parts of these `heights` with the `vertical_gap` between them.
function side_panel_column_height(heights::AbstractVector{<:Real}, vertical_gap::Real)::Float64
    return isempty(heights) ? 0.0 : sum(heights) + vertical_gap * (length(heights) - 1)
end

# The ranking of a split into columns: the total wasted area, the sum of the squared waste per column, and the number of
# (non-empty) columns, to be minimized in this order.
function side_panel_ranking(
    parts::AbstractVector{SidePanelPart},
    column_per_part::AbstractVector{<:Integer},
)::Tuple{Float64, Float64, Int}
    total_waste = 0.0
    total_squared_waste = 0.0
    n_columns = 0
    for column in unique(column_per_part)
        column_parts = parts[column_per_part .== column]
        column_width = maximum(part.width for part in column_parts)
        waste = column_width - sum(part.width * part.height for part in column_parts)
        total_waste += waste
        total_squared_waste += waste^2
        n_columns += 1
    end
    return (total_waste, total_squared_waste, n_columns)
end

# Whether the `ranking` is better than the `best_ranking` (ignoring floating point noise).
function is_better_side_panel_ranking(ranking::Tuple, best_ranking::Maybe{Tuple})::Bool
    if best_ranking === nothing
        return true
    end
    for (value, best_value) in zip(ranking, best_ranking)
        if value < best_value - SIDE_PANEL_EPSILON
            return true
        elseif value > best_value + SIDE_PANEL_EPSILON
            return false
        end
    end
    return false
end

# The state of the search for the best split of the parts of the side panel into columns: the column of each part so
# far (zero for an unplaced one), and the best split found so far with its ranking.
mutable struct SidePanelSearch
    parts::Vector{SidePanelPart}
    vertical_gap::Float64
    unpinned_indices::Vector{Int}  # As `findall` returns them.
    total_area::Float64
    column_per_part::Vector{Int32}
    best_column_per_part::Maybe{Vector{Int32}}
    best_ranking::Maybe{Tuple{Float64, Float64, Int}}
end

# The column of each part in the best split, searching every split.
function best_side_panel_columns(parts::AbstractVector{SidePanelPart}, vertical_gap::Real)::Vector{Int32}
    column_per_part, n_pinned_columns = pinned_side_panel_columns(parts)
    search = SidePanelSearch(
        parts,
        vertical_gap,
        findall(==(0), column_per_part),
        sum(part.width * part.height for part in parts),
        column_per_part,
        nothing,
        nothing,
    )
    search_side_panel_columns!(search, 1, n_pinned_columns)
    best_column_per_part = search.best_column_per_part
    @assert best_column_per_part !== nothing
    return best_column_per_part
end

# Place the unpinned parts from the `next_unpinned` one on, given the `n_columns` used so far. Each goes in turn into
# any column with room for it, or into a new column after the last.
function search_side_panel_columns!(search::SidePanelSearch, next_unpinned::Integer, n_columns::Integer)::Nothing
    parts = search.parts
    column_per_part = search.column_per_part

    # Adding parts never narrows a column, so the waste of the columns so far is a lower bound of the final waste.
    best_ranking = search.best_ranking
    if best_ranking !== nothing
        partial_width = sum(
            maximum(part.width for (part, part_column) in zip(parts, column_per_part) if part_column == column) for
            column in unique(column_per_part) if column != 0;
            init = 0.0,
        )::Float64
        if partial_width - search.total_area > best_ranking[1] + SIDE_PANEL_EPSILON
            return nothing
        end
    end

    if next_unpinned > length(search.unpinned_indices)
        ranking = side_panel_ranking(parts, column_per_part)
        if is_better_side_panel_ranking(ranking, search.best_ranking)
            search.best_ranking = ranking
            search.best_column_per_part = copy(column_per_part)
        end
        return nothing
    end

    part_index = search.unpinned_indices[next_unpinned]
    for column in 1:(n_columns + 1)
        if has_side_panel_room(parts, column_per_part, column, part_index, search.vertical_gap)
            column_per_part[part_index] = column
            search_side_panel_columns!(search, next_unpinned + 1, max(n_columns, column))
            column_per_part[part_index] = 0
        end
    end
    return nothing
end

# The column of each part, placing the tallest unpinned parts first, each in the first column with room for it.
function first_fit_side_panel_columns(parts::AbstractVector{SidePanelPart}, vertical_gap::Real)::Vector{Int32}
    column_per_part, n_columns = pinned_side_panel_columns(parts)
    unpinned_indices = findall(==(0), column_per_part)
    sort!(unpinned_indices; by = index -> -parts[index].height, alg = MergeSort)
    for part_index in unpinned_indices
        for column in 1:(n_columns + 1)
            if has_side_panel_room(parts, column_per_part, column, part_index, vertical_gap)
                column_per_part[part_index] = column
                n_columns = max(n_columns, column)
                break
            end
        end
    end
    return column_per_part
end

# Whether the `column` has room for the part of the `part_index`, given the `column_per_part` so far. The parts of the
# column and this one, with the `vertical_gap` between them, must fit in its height, and at most one of them may
# continue a legend from the previous column.
function has_side_panel_room(
    parts::AbstractVector{SidePanelPart},
    column_per_part::AbstractVector{<:Integer},
    column::Integer,
    part_index::Integer,
    vertical_gap::Real,
)::Bool
    column_indices = findall(==(column), column_per_part)
    if parts[part_index].is_continuation && any(index -> parts[index].is_continuation, column_indices)
        return false
    end
    heights = Float32[parts[index].height for index in column_indices]
    push!(heights, parts[part_index].height)
    return side_panel_column_height(heights, vertical_gap) <= 1 + SIDE_PANEL_EPSILON
end

# The place of each part given its column, and the width of the whole panel.
function side_panel_places(
    parts::AbstractVector{SidePanelPart},
    column_per_part::AbstractVector{<:Integer},
    horizontal_gap::Real,
    vertical_gap::Real,
)::Tuple{Vector{SidePanelPlace}, Float64}
    x_offset_per_column = Dict{Int, Float32}()
    panel_width = 0.0
    for column in sort(unique(column_per_part))
        x_offset_per_column[column] = panel_width + horizontal_gap
        panel_width +=
            horizontal_gap +
            maximum(part.width for (part, part_column) in zip(parts, column_per_part) if part_column == column)
    end

    # The parts of each column are stacked from the top by their `order` (the sort is stable, so ties keep their order),
    # after the part which continues a legend (if any).
    y_top_per_column = Dict{Int, Float32}(column => 1 for column in keys(x_offset_per_column))
    n_parts_per_column = Dict{Int, Int}(column => 0 for column in keys(x_offset_per_column))
    pixels_per_column = Dict{Int, Float32}(column => 0 for column in keys(x_offset_per_column))
    places = Vector{SidePanelPlace}(undef, length(parts))
    for part_index in sort(
        collect(eachindex(parts));
        by = index -> (!parts[index].is_continuation, parts[index].order),
        alg = MergeSort,
    )
        column = column_per_part[part_index]
        places[part_index] = SidePanelPlace(;
            column,
            x_offset = x_offset_per_column[column],
            y_top = y_top_per_column[column],
            n_parts_above = n_parts_per_column[column],
            pixels_above = pixels_per_column[column],
        )
        y_top_per_column[column] -= parts[part_index].height + vertical_gap
        n_parts_per_column[column] += 1
        pixels_per_column[column] += something(parts[part_index].pixel_height, 0)
    end

    return (places, panel_width)
end

# The sizes of a Plotly legend, in pixels, as measured in Kaleido's renders (with fonts of 8 to 24 pixels): the width
# before a label (the symbol) and after it (the padding, rounded up), the width beyond a wider title, the least height
# of a row's text, the height of a row beyond its text, and the height of the padding. A row's text (and each line of
# the title) is `TEXT_LINE_HEIGHT` times as tall as its font size.
const PLOTLY_LEGEND_LABEL_EXTRA_WIDTH = 46
const PLOTLY_LEGEND_TITLE_EXTRA_WIDTH = 6
const PLOTLY_LEGEND_LEAST_ROW_TEXT_HEIGHT = 16
const PLOTLY_LEGEND_ROW_EXTRA_HEIGHT = 3
const PLOTLY_LEGEND_EXTRA_HEIGHT = 10

# The sizes of a Plotly color bar, in pixels: its thickness, the width beyond its widest tick label, and the width
# beyond a wider title of 14 pixels (which grows with the title's font size).
const PLOTLY_COLORS_SCALE_THICKNESS = 30
const PLOTLY_COLORS_SCALE_TICKS_EXTRA_WIDTH = 2
const PLOTLY_COLORS_SCALE_TITLE_EXTRA_WIDTH = 2

# The width in pixels of a Plotly legend of entries with these `labels` and the `title` (if any), with the fonts of the
# `legend_configuration`.
function legend_pixel_width(
    labels::AbstractVector{<:AbstractString};
    title::Maybe{AbstractString},
    legend_configuration::LegendConfiguration,
)::Float64
    width =
        maximum(text_size(label, legend_configuration.font).width for label in labels; init = 0.0) +
        PLOTLY_LEGEND_LABEL_EXTRA_WIDTH
    if title !== nothing
        width = max(width, text_size(title, legend_configuration.title_font).width + PLOTLY_LEGEND_TITLE_EXTRA_WIDTH)
    end
    # Plotly rounds the legend's box up to whole pixels.
    return ceil(width)
end

# The natural height in pixels of a Plotly legend of `n_entries` and the `title` (if any), with the font sizes of the
# `legend_configuration`. Each line of the title is a row of its own.
function legend_pixel_height(
    n_entries::Int;
    title::Maybe{AbstractString},
    legend_configuration::LegendConfiguration,
)::Float64
    row_height =
        max(TEXT_LINE_HEIGHT * legend_configuration.font.size, PLOTLY_LEGEND_LEAST_ROW_TEXT_HEIGHT) +
        PLOTLY_LEGEND_ROW_EXTRA_HEIGHT
    title_height =
        title === nothing ? 0.0 : n_text_lines(title) * TEXT_LINE_HEIGHT * legend_configuration.title_font.size
    return ceil(row_height * n_entries + title_height + PLOTLY_LEGEND_EXTRA_HEIGHT)
end

# The width in pixels of a Plotly color bar with these `tick_labels` and the `title` (if any), with the fonts of the
# `legend_configuration`.
function colors_scale_pixel_width(
    tick_labels::AbstractVector{<:AbstractString};
    title::Maybe{AbstractString},
    legend_configuration::LegendConfiguration,
)::Float64
    width =
        PLOTLY_COLORS_SCALE_THICKNESS +
        maximum(tick_label_pixel_width(label; font = legend_configuration.font) for label in tick_labels; init = 0.0) +
        PLOTLY_COLORS_SCALE_TICKS_EXTRA_WIDTH
    if title !== nothing
        title_font = legend_configuration.title_font
        width = max(
            width,
            text_size(title, title_font).width + PLOTLY_COLORS_SCALE_TITLE_EXTRA_WIDTH * title_font.size / 14,
        )
    end
    return width
end

# The text of a prefix or a suffix of ticks, without its HTML tags (if any).
function plain_ticks_affix(affix::Maybe{AbstractString})::String
    return affix === nothing ? "" : replace(affix, r"<[^>]*>" => "")
end

# The ticks Plotly draws for a `scale` whose (scaled) values are in the `scaled_range`, when it aims at `n_ticks` ticks:
# their scaled values, and their labels as far as their widths are concerned. This holds for a color bar and for an
# axis. For a `Log10Base` scale they follow Plotly's rules for a log axis (see `log10_plotly_ticks`). For the rest,
# Plotly picks the ticks of a linear axis (a step of 2, 5 or 10 times a power of 10). It shows each value with 2 more
# decimals than the step's leading digit needs, less any trailing zeros. In its SI form, every label of the axis has the
# same power of 1000, from the larger end of the range (see `LINEAR_SI_SUFFIXES`). Each label is the wider of its plain
# and its SI form. With `ticks_digits`, each label is the value with these digits instead. Negative values have
# Plotly's minus sign. The labels are in the `font`, whose face decides which form is wider.
function plotly_ticks(
    scale::ScaleConfiguration,
    scaled_range::Range,
    n_ticks::Real;
    font::FontConfiguration,
)::Tuple{Vector{Float64}, Vector{String}}
    suffix = plain_ticks_affix(axis_ticks_suffix(scale))

    if scale.log_base === Log10Base
        log10_values, log10_labels =
            log10_plotly_ticks(scaled_range, n_ticks; scale.ticks_digits, font_size = font.size)
        return (log10_values, String[is_minor_log_tick_label(label) ? label : label * suffix for label in log10_labels])
    end

    prefix = plain_ticks_affix(axis_ticks_prefix(scale))
    span = scaled_range.maximum - scaled_range.minimum
    if span == 0
        values = [Float64(scaled_range.minimum)]
        places = single_value_places(scaled_range.minimum)
    else
        rough_step = span / Float64(n_ticks)  # In `Float64` like Plotly, which matters at the thresholds.
        power = floor(Int, log10(rough_step))
        multiplier = rough_step / exp10(power)
        step = (multiplier < 2 ? 2 : multiplier < 5 ? 5 : 10) * exp10(power)
        places = 2 - floor(Int, log10(step) + 0.01)  # Plotly's `tickround`, which may be negative.
        first_index = ceil(Int, scaled_range.minimum / step - 1e-9)
        last_index = floor(Int, scaled_range.maximum / step + 1e-9)
        values = Float64[index * step for index in first_index:last_index]
    end

    largest = max(abs(scaled_range.minimum), abs(scaled_range.maximum))
    range_exponent = largest == 0 ? 0 : floor(Int, log10(largest) + 0.01)
    si_thousands = range_exponent > 3 ? round(Int, (range_exponent - 1) / 3) : 0
    if si_thousands > length(LINEAR_SI_SUFFIXES)
        si_thousands = 0
    end

    ticks_digits = scale.ticks_digits
    labels = String[]
    for value in values
        if ticks_digits === nothing
            plain = decimal_text(value, fewest_places(value, max(0, places)))
            if si_thousands > 0 && value != 0
                mantissa = value / exp10(3 * si_thousands)
                mantissa_places = fewest_places(mantissa, max(0, places + 3 * si_thousands))
                si = decimal_text(mantissa, mantissa_places) * LINEAR_SI_SUFFIXES[si_thousands]
            else
                si = plain
            end
            label = text_size(si, font).width > text_size(plain, font).width ? si : plain
        else
            label = decimal_text(value, ticks_digits)
        end
        push!(labels, prefix * replace(label, "-" => "\u2212") * suffix)
    end
    return (Float64.(values), labels)
end

# The labels of the ticks Plotly draws (see `plotly_ticks`).
function plotly_tick_labels(
    scale::ScaleConfiguration,
    scaled_range::Range,
    n_ticks::Real;
    font::FontConfiguration,
)::Vector{String}
    return plotly_ticks(scale, scaled_range, n_ticks; font)[2]
end

# Every tick label Plotly could draw on an axis of the `scale` whose (scaled) values are in the `scaled_range`, whatever
# the axis' length: the width of each in pixels (in the `font`), and its position as a fraction of the range (0 at its
# minimum). Plotly aims at between 5 and 10 ticks (one per 40 pixels of a vertical axis, or 80 of a horizontal one,
# clamped to 4..9, plus 1). Every step it can pick for a count in that range, it also picks for a whole count, so trying
# those covers them all.
function axis_ticks_candidates(
    scale::ScaleConfiguration,
    scaled_range::Range;
    font::FontConfiguration,
)::Tuple{Vector{Float32}, Vector{Float32}}
    span = scaled_range.maximum - scaled_range.minimum
    widths = Float32[]
    positions = Float32[]
    for n_ticks in 5:10
        values, labels = plotly_ticks(scale, scaled_range, n_ticks; font)
        append!(widths, tick_label_pixel_width.(labels; font))
        append!(positions, span == 0 ? fill(0.5f0, length(values)) : (values .- scaled_range.minimum) ./ span)
    end
    return (widths, positions)
end

# How far a label reaches from its tick, in pixels: `depth` away from the axis, and `before` and `after` the tick
# along the axis (left and right of an x tick, above and below a y tick).
@kwdef struct LabelExtent
    depth::Float64
    before::Float64
    after::Float64
end

# The extent of a label `width` pixels wide and `height` tall, drawn at the `screen_angle` (between -90 and 90) beside
# an axis (vertical if `is_vertical_axis`), anchored at its tick the way Plotly anchors tick labels. A horizontal or
# vertical label is centered on its tick. A label which rises to the right (a negative angle) ends at its tick, so it
# hangs to the left of an x tick and below a y tick. One which falls to the right starts at its tick, so it hangs to the
# right of an x tick and above a y tick.
function rotated_label_extent(; width::Real, height::Real, screen_angle::Real, is_vertical_axis::Bool)::LabelExtent
    @assert -90 <= screen_angle <= 90
    cosine = abs(cosd(screen_angle))
    sine = abs(sind(screen_angle))
    box_width = width * cosine + height * sine
    box_height = width * sine + height * cosine

    if is_vertical_axis
        depth = box_width
        along = box_height
    else
        depth = box_height
        along = box_width
    end

    if -90 < screen_angle < 0
        before, after = is_vertical_axis ? (0.0, along) : (along, 0.0)
    elseif 0 < screen_angle < 90
        before, after = is_vertical_axis ? (along, 0.0) : (0.0, along)
    else
        before = after = along / 2
    end

    return LabelExtent(; depth, before, after)
end

# How far the tick labels of an axis (vertical if `is_vertical_axis`) showing the `scaled_range` reach back past the
# start of its data (left of an x axis, below a y axis), in pixels: the most that any label Plotly may pick reaches
# from its tick toward the start, at the axis' angle, less its tick's distance from the start along the `least_length`
# of the data (a lower bound, as for `add_labels!`). It is at most 0 if none reaches past the start.
function tick_labels_reach_before_start(
    axis_configuration::AxisConfiguration,
    scaled_range::Range;
    is_vertical_axis::Bool,
    least_length::Real,
)::Float64
    if !axis_configuration.show_ticks
        return 0.0
    end
    ticks_font = axis_configuration.ticks_font
    widths, positions = axis_ticks_candidates(axis_configuration.scale, scaled_range; font = ticks_font)
    screen_angle = axis_screen_ticks_angle(axis_configuration.ticks_angle, is_vertical_axis)
    reach = 0.0
    for (width, position) in zip(widths, positions)
        extent = rotated_label_extent(; width, height = ticks_font.size, screen_angle, is_vertical_axis)
        reach_toward_start = is_vertical_axis ? extent.after : extent.before
        reach = max(reach, reach_toward_start - position * least_length)
    end
    return reach
end

# How far the baseline of an x tick label is from the axis' line beyond the label's font size, in pixels (measured
# with Plotly 4.1.1).
const PLOTLY_X_TICK_LABELS_BASELINE = 1

# How far the end of a y tick label is from the axis' line, in pixels: half the line's width (Plotly's `labelStandoff`).
const PLOTLY_Y_TICK_LABELS_END = 0.5

# How far the baseline of a y tick label is below its tick, as a fraction of the label's font size (Plotly's
# `MID_SHIFT`).
const PLOTLY_Y_TICK_LABELS_BASELINE = 0.35

# The center of the box of a tick label `width` pixels wide and `font_size` tall, drawn at a slanted `screen_angle`
# (not 0, 90 or -90) beside an axis (vertical if `is_vertical_axis`). It is relative to the label's tick on the axis'
# line, in screen pixels (x to the right, y down). Plotly puts a point of the label's baseline at a fixed offset from
# its tick. This point is the start of the text for a positive angle on an x axis, and its end otherwise. Plotly then
# rotates the label about the point half a font above this one.
function slanted_tick_label_center(;
    width::Real,
    font_size::Real,
    screen_angle::Real,
    is_vertical_axis::Bool,
)::NTuple{2, Float64}
    @assert !(screen_angle in (-90, 0, 90))
    if is_vertical_axis
        pivot = (-PLOTLY_Y_TICK_LABELS_END, (PLOTLY_Y_TICK_LABELS_BASELINE - 0.5) * font_size)
        text_sign = -1
    else
        pivot = (0.0, PLOTLY_X_TICK_LABELS_BASELINE + font_size / 2)
        text_sign = screen_angle > 0 ? 1 : -1
    end
    half_text = text_sign * width / 2
    return (pivot[1] + half_text * cosd(screen_angle), pivot[2] + half_text * sind(screen_angle))
end

# The shifts of a second box along the `step` (a unit vector in screen pixels) during which it is closer than the
# `clearance` to a first box. Both boxes are `height` tall and drawn at the same slanted `screen_angle`. The first is
# `first_width` wide around its `first_center`, and the second is `second_width` wide around its `second_center`. The
# shifts form an open interval. This is `nothing` if the boxes are never that close.
function slanted_boxes_overlap_shifts(;
    first_center::NTuple{2, Real},
    first_width::Real,
    second_center::NTuple{2, Real},
    second_width::Real,
    height::Real,
    screen_angle::Real,
    step::NTuple{2, Real},
    clearance::Real,
)::Maybe{NTuple{2, Float64}}
    along = (cosd(screen_angle), sind(screen_angle))
    across = (-sind(screen_angle), cosd(screen_angle))
    delta = second_center .- first_center
    low = -Inf
    high = Inf
    for (direction, half_size) in ((along, (first_width + second_width) / 2 + clearance), (across, height + clearance))
        slope = sum(step .* direction)
        @assert slope != 0
        position = sum(delta .* direction)
        first_end = (-half_size - position) / slope
        second_end = (half_size - position) / slope
        low = max(low, min(first_end, second_end))
        high = min(high, max(first_end, second_end))
    end
    if low < high
        return (low, high)
    else
        return nothing
    end
end

# The shifts of the data of an axis during which a slanted tick label is closer than the `clearance` to a label beside
# the start of the data. The axis is vertical if `is_vertical_axis`, and shows the `scaled_range`. A shift moves the
# data away from the label. The label is `label_width` wide, drawn at the same angle as the tick labels, and centered at
# `label_center`. This center is relative to the start of the data on the axis' line, in screen pixels (x to the
# right, y down). Each tick label Plotly may pick is placed along the `least_length` of the data (a lower bound, as for
# `add_labels!`).
function slanted_tick_labels_overlap_shifts(
    axis_configuration::AxisConfiguration,
    scaled_range::Range;
    is_vertical_axis::Bool,
    least_length::Real,
    label_center::NTuple{2, Real},
    label_width::Real,
    clearance::Real,
)::Vector{NTuple{2, Float64}}
    overlap_shifts = NTuple{2, Float64}[]
    if axis_configuration.show_ticks
        font_size = axis_configuration.ticks_font.size
        screen_angle = axis_screen_ticks_angle(axis_configuration.ticks_angle, is_vertical_axis)
        step = is_vertical_axis ? (0.0, -1.0) : (1.0, 0.0)
        widths, positions =
            axis_ticks_candidates(axis_configuration.scale, scaled_range; font = axis_configuration.ticks_font)
        for (width, position) in zip(widths, positions)
            tick_label_center =
                slanted_tick_label_center(; width, font_size, screen_angle, is_vertical_axis) .+
                (position * least_length) .* step
            overlap = slanted_boxes_overlap_shifts(;
                first_center = label_center,
                first_width = label_width,
                second_center = tick_label_center,
                second_width = width,
                height = font_size,
                screen_angle,
                step,
                clearance,
            )
            if overlap !== nothing
                push!(overlap_shifts, overlap)
            end
        end
    end
    return overlap_shifts
end

# Grow the `sides_content` to hold a group of labels beside a vertical (left) or horizontal (bottom) axis: each of the
# `widths` wide, at its position (a fraction of the plot's area, 0 at its bottom or left end), all `height` tall at the
# `screen_angle`, `gap` pixels from the axis, followed by a title `title_height` tall (0 for none) `standoff` pixels
# beyond them. A label near an end of the axis may reach past it, into the side next to it, by its reach along the axis
# less its distance from that end (see `SidesContent`). Labels on the `is_far_side` of the plot (right of a vertical
# axis, or above a horizontal one) grow the `right_names` or the `top_names` instead.
function add_labels!(
    sides_content::SidesContent;
    widths::AbstractVector{<:Real},
    positions::AbstractVector{<:Real},
    height::Real,
    screen_angle::Real,
    is_vertical_axis::Bool,
    gap::Real,
    title_height::Real = 0,
    standoff::Real = 0,
    line_offset::Real = 0,
    is_far_side::Bool = false,
)::Float64
    @assert length(widths) == length(positions)
    least_length = is_vertical_axis ? sides_content.least_plot_size.height : sides_content.least_plot_size.width
    depth = 0.0
    before = 0.0
    after = 0.0
    for (width, position) in zip(widths, positions)
        extent = rotated_label_extent(; width, height, screen_angle, is_vertical_axis)
        depth = max(depth, extent.depth)
        # Before the tick is to its left on an x axis, and above it on a y axis, where the axis runs up from 0.
        before_distance = (is_vertical_axis ? 1 - position : position) * least_length
        after_distance = (is_vertical_axis ? position : 1 - position) * least_length
        before = max(before, extent.before - before_distance)
        after = max(after, extent.after - after_distance)
    end

    labels_depth = max(0.0, depth + gap - line_offset)
    depth = labels_depth
    if title_height > 0
        depth += standoff + title_height
    end
    if is_vertical_axis
        if is_far_side
            sides_content.right_names = max(sides_content.right_names, depth)
        else
            sides_content.left = max(sides_content.left, depth)
        end
        sides_content.top = max(sides_content.top, before)
        sides_content.bottom = max(sides_content.bottom, after)
    else
        if is_far_side
            sides_content.top_names = max(sides_content.top_names, depth)
        else
            sides_content.bottom = max(sides_content.bottom, depth)
        end
        sides_content.left = max(sides_content.left, before)
        sides_content.right = max(sides_content.right, after)
    end
    return labels_depth
end

# Grow the sides of the `sides_content` to hold markers which extend past the plot's border. A marker of a radius (in
# pixels) at a fraction (from 0 to 1) of the plot along each axis reaches past a side by its radius less its distance
# from that side, in the least plot. Without `y_fractions` (e.g., when Plotly stacks the values), the markers may be
# anywhere along the y axis.
function add_markers!(
    sides_content::SidesContent;
    x_fractions::AbstractVector{<:Real},
    y_fractions::Maybe{AbstractVector{<:Real}},
    radii::AbstractVector{<:Real},
)::Nothing
    @assert length(x_fractions) == length(radii)
    @assert y_fractions === nothing || length(y_fractions) == length(radii)
    least_width = sides_content.least_plot_size.width
    least_height = sides_content.least_plot_size.height
    for (index, radius) in enumerate(radii)
        x_fraction = x_fractions[index]
        sides_content.left = max(sides_content.left, radius - x_fraction * least_width)
        sides_content.right = max(sides_content.right, radius - (1 - x_fraction) * least_width)
        y_fraction = y_fractions === nothing ? nothing : y_fractions[index]
        sides_content.bottom =
            max(sides_content.bottom, y_fraction === nothing ? radius : radius - y_fraction * least_height)
        sides_content.top =
            max(sides_content.top, y_fraction === nothing ? radius : radius - (1 - y_fraction) * least_height)
    end
    return nothing
end

# The default order in a column of the side panel of each kind of part (see `LegendConfiguration`).
const CATEGORICAL_LEGEND_ORDER = 1
const COLORS_SCALE_ORDER = 2
const SIZES_LEGEND_ORDER = 3

# The default height of a color bar, as a fraction of the plot's height.
const COLORS_SCALE_DEFAULT_HEIGHT = 0.5

# How far down our title label of a legend is from the legend's top, in pixels, to be exactly where Plotly draws its
# own title (measured in Kaleido's renders).
const LEGEND_TITLE_Y_SHIFT = -5

# The pixels a legend's height (as a fraction of the plot's height) gets beyond its entries. Plotly adds a scroll bar
# when the entries are taller than this height, and converting the fraction back to pixels may round below them.
const LEGEND_HEIGHT_SLACK = 1

# The number of ticks Plotly aims at on the color bar of the `colors_configuration` (from its length in pixels).
function colors_scale_n_ticks(colors_configuration::ColorsConfiguration, sides_content::SidesContent)::Float64
    pixel_length =
        prefer_data(colors_configuration.legend.height, COLORS_SCALE_DEFAULT_HEIGHT) * sides_content.plot_size.height
    return clamp(pixel_length / PLOTLY_VERTICAL_PIXELS_PER_TICK, 4, 9) + 1
end

# The side panel items of a Plotly `legend` of entries with these `labels` and the `title` (if any), configured by the
# `legend_configuration` (if any), whose order in its column is the `default_order` unless configured otherwise. A
# legend taller than the plot is split into columns (unless its height is configured), with an item per column (see
# `legend_n_entries_per_column`). Each column but the last is as tall as the plot. Only the first column has the title.
# Every column is as wide as the widest label, since the entries of each column are known only when the figure is made
# (see `move_legend_entries!`).
function legend_side_panel_items(;
    legend::AbstractString,
    labels::AbstractVector{<:AbstractString},
    title::Maybe{AbstractString},
    legend_configuration::Maybe{LegendConfiguration} = nothing,
    default_order::Real,
    sides_content::SidesContent,
)::Vector{SidePanelItem}
    configuration = something(legend_configuration, LegendConfiguration())
    plot_height = sides_content.plot_size.height
    if configuration.height === nothing
        n_entries_per_column =
            legend_n_entries_per_column(length(labels); title, legend_configuration = configuration, plot_height)
    else
        n_entries_per_column = [length(labels)]
    end
    n_columns = length(n_entries_per_column)
    legend_labels = String[String(label) for label in labels]
    first_column = configuration.column

    items = SidePanelItem[]
    for (column_index, n_entries) in enumerate(n_entries_per_column)
        column_title = column_index == 1 ? title : nothing
        if column_index < n_columns
            height = 1.0
            pixel_height = nothing
        else
            natural_pixel_height =
                legend_pixel_height(n_entries; title = column_title, legend_configuration = configuration) +
                LEGEND_HEIGHT_SLACK
            natural_height = natural_pixel_height / plot_height
            # Unless its height is configured, or capped at the plot's height, the legend is as tall as its entries.
            is_natural_height = configuration.height === nothing && natural_height < 1
            height = something(configuration.height, min(natural_height, 1.0))
            pixel_height = is_natural_height ? natural_pixel_height : nothing
        end
        part = SidePanelPart(;
            width = something(
                configuration.width,
                legend_pixel_width(labels; title = column_title, legend_configuration = configuration),
            ),
            height,
            pixel_height,
            column = first_column === nothing ? nothing : first_column + column_index - 1,
            order = something(configuration.order, default_order),
            is_continuation = column_index > 1,
        )
        push!(
            items,
            SidePanelItem(;
                part,
                legend,
                title = column_title,
                font = configuration.font,
                title_font = configuration.title_font,
                labels = legend_labels,
                n_entries,
            ),
        )
    end
    return items
end

# The number of entries in each column of a Plotly legend of `n_entries` and the `title` (if any), with the font sizes
# of the `legend_configuration`, in a plot of `plot_height` pixels. A legend which fits in this height has one column.
# Otherwise each column but the last holds as many entries as fit (at least one), and only the first column has the
# title.
function legend_n_entries_per_column(
    n_entries::Integer;
    title::Maybe{AbstractString},
    legend_configuration::LegendConfiguration,
    plot_height::Real,
)::Vector{Int}
    function does_fit(n_column_entries::Integer, column_title::Maybe{AbstractString})::Bool
        return legend_pixel_height(n_column_entries; title = column_title, legend_configuration) +
               LEGEND_HEIGHT_SLACK <= plot_height
    end

    n_entries_per_column = Int[]
    n_left_entries = Int(n_entries)
    column_title = title
    while n_left_entries > 1 && !does_fit(n_left_entries, column_title)
        n_column_entries = 1
        while does_fit(n_column_entries + 1, column_title)
            n_column_entries += 1
        end
        push!(n_entries_per_column, n_column_entries)
        n_left_entries -= n_column_entries
        column_title = nothing
    end
    push!(n_entries_per_column, n_left_entries)
    return n_entries_per_column
end

# The side panel item of the color bar of the Plotly `color_axis` of a `colors_configuration`, whose (scaled) values are
# in the `ticks_range`, with the `title` (if any).
function colors_scale_side_panel_item(;
    color_axis::AbstractString,
    colors_configuration::ColorsConfiguration,
    ticks_range::Range,
    title::Maybe{AbstractString},
    sides_content::SidesContent,
)::SidePanelItem
    legend_configuration = colors_configuration.legend
    tick_labels = plotly_tick_labels(
        colors_configuration.scale,
        ticks_range,
        colors_scale_n_ticks(colors_configuration, sides_content);
        legend_configuration.font,
    )
    part = SidePanelPart(;
        width = something(
            legend_configuration.width,
            colors_scale_pixel_width(tick_labels; title, legend_configuration),
        ),
        height = something(legend_configuration.height, COLORS_SCALE_DEFAULT_HEIGHT),
        column = legend_configuration.column,
        order = something(legend_configuration.order, COLORS_SCALE_ORDER),
    )
    return SidePanelItem(; part, color_axis, title)
end

"""
    place_side_panel!(
        layout::Layout,
        figure_configuration::FigureConfiguration,
        items::AbstractVector{SidePanelItem};
        sides_content::SidesContent,
        pixel_patches::Maybe{PixelPatches} = nothing,
    )::Nothing

Place the legends and color bars of the `items` in the side panel to the right of the plot, as described in
[`FigureConfiguration`](@ref SomeGraphs.SomeGraphsSchema.FigureConfiguration), and add its width to the right of the
`sides_content`. This must be called after everything else was added to the `layout`, and before
[`set_layout_margins!`](@ref).

Plotly can't place a legend at a pixel offset, so a legend is anchored at the plot's right edge, with its entries
indented to its column, and a transparent background. Plotly doesn't indent the legend's title, so this is drawn as
a text label above the legend's (transparent) title. A color bar is placed at its column by its padding.

A legend taller than the plot has an item per column. Each column after the first is a Plotly legend of its own, and
[`plotly_figure`](@ref) moves the entries of each column to its legend.

The gaps between the parts of a column are pixels. The `pixel_patches` (if any) record how to keep them exact when the
plot is drawn at another height.
"""
function place_side_panel!(
    layout::Layout,
    figure_configuration::FigureConfiguration,
    items::AbstractVector{SidePanelItem};
    sides_content::SidesContent,
    pixel_patches::Maybe{PixelPatches} = nothing,
)::Nothing
    if isempty(items)
        return nothing
    end

    vertical_gap = figure_configuration.legends_gap / sides_content.plot_size.height
    places, panel_width = pack_side_panel_parts(
        SidePanelPart[item.part for item in items];
        horizontal_gap = figure_configuration.legends_gap,
        vertical_gap,
    )
    # The side panel is beyond the names on the far side of the plot, if any.
    panel_offset = sides_content.right_names
    sides_content.right = max(sides_content.right, panel_offset + panel_width)

    if !haskey(layout, :annotations)
        layout[:annotations] = []
    end
    annotations = layout[:annotations]

    # The top of a part below others in its column is below their gaps, and below the legends among them which are as
    # tall as their entries, which are all pixels. So its `y` (a fraction of the plot's height) is affine in the scalar
    # `1 / L`, where `L` is the plot's height.
    function add_y_top_pixel_patch!(path::AbstractString, place::SidePanelPlace)::Nothing
        if pixel_patches !== nothing && place.n_parts_above > 0
            pixels_above = place.pixels_above + place.n_parts_above * figure_configuration.legends_gap
            add_pixel_scalar!(pixel_patches, "height"; axis = "y")
            add_pixel_patch!(
                pixel_patches;
                path,
                scalar = "height",
                base = place.y_top + pixels_above / sides_content.plot_size.height,
                rate = -pixels_above,
            )
        end
        return nothing
    end

    legend_per_item = add_legends_columns!(layout, items)
    for (item, legend_name, place) in zip(items, legend_per_item, places)
        if legend_name !== nothing
            legend = layout[legend_name]
            legend[:x] = 1
            legend[:xanchor] = "left"
            legend[:y] = place.y_top
            add_y_top_pixel_patch!("$(legend_name).y", place)
            legend[:yanchor] = "top"
            legend[:indentation] = panel_offset + place.x_offset
            legend[:bgcolor] = NO_COLOR
            legend[:font] = plotly_font(item.font)
            legend[:maxheight] = item.part.height
            pixel_height = item.part.pixel_height
            if pixel_patches !== nothing && pixel_height !== nothing
                add_pixel_scalar!(pixel_patches, "height"; axis = "y")
                add_pixel_patch!(
                    pixel_patches;
                    path = "$(legend_name).maxheight",
                    scalar = "height",
                    base = 0,
                    rate = pixel_height,
                )
            end
            if item.title !== nothing
                # The transparent title is in the visible label's font, so Plotly sizes the legend for that label.
                transparent_title_font = plotly_font(item.title_font)
                transparent_title_font[:color] = NO_COLOR
                legend[:title] = Dict{Symbol, Any}(:text => item.title, :font => transparent_title_font)
                push!(
                    annotations,
                    Dict{Symbol, Any}(
                        :text => item.title,
                        :showarrow => false,
                        :x => 1,
                        :xref => "paper",
                        :xanchor => "left",
                        :xshift => panel_offset + place.x_offset,
                        :y => place.y_top,
                        :yref => "paper",
                        :yanchor => "top",
                        :yshift => LEGEND_TITLE_Y_SHIFT,
                        :font => plotly_font(item.title_font),
                        :align => "left",
                    ),
                )
                add_y_top_pixel_patch!("annotations[$(length(annotations) - 1)].y", place)
            end
        else
            @assert item.color_axis !== nothing
            colorbar = dict_value(layout[item.color_axis], :colorbar)
            colorbar[:x] = 1
            colorbar[:xanchor] = "left"
            colorbar[:xpad] = panel_offset + place.x_offset
            colorbar[:y] = place.y_top
            add_y_top_pixel_patch!("$(item.color_axis).colorbar.y", place)
            colorbar[:yanchor] = "top"
            colorbar[:ypad] = 0
            colorbar[:len] = item.part.height
            colorbar[:lenmode] = "fraction"
            colorbar[:thickness] = PLOTLY_COLORS_SCALE_THICKNESS
        end
    end

    return nothing
end

# The key of a layout's `meta` holding the `SplitLegend` of each Plotly legend split into columns, from
# `add_legends_columns!` to `move_legend_entries!`, which removes it.
const SPLIT_LEGENDS_KEY = "some_graphs_split_legends"

# A legend split into columns: the `labels` of its entries, and the Plotly legend and number of entries of each of its
# `columns`.
struct SplitLegend
    labels::Set{String}
    columns::Vector{Tuple{String, Int}}
end

# Add a Plotly legend to the `layout` for each column of a legend after its first, numbered after the legends of the
# layout. It has the settings of the legend's first column, without the title. Record the `SplitLegend` of each split
# legend in the layout's `meta`, for `move_legend_entries!`. Return the Plotly legend of each of the `items` (`nothing`
# for a color bar).
function add_legends_columns!(layout::Layout, items::AbstractVector{SidePanelItem})::Vector{Maybe{String}}
    n_legends = n_layout_legends(layout)
    legend_per_item = Maybe{String}[]
    split_legends = Dict{String, SplitLegend}()
    for item in items
        legend = item.legend
        if legend === nothing
            push!(legend_per_item, nothing)
        else
            if item.part.is_continuation
                n_legends += 1
                column_legend = plotly_legend(n_legends)
                column_settings = copy(layout[legend])
                delete!(column_settings, :title)
                layout[column_legend] = column_settings
            else
                column_legend = legend
                split_legends[legend] = SplitLegend(Set(item.labels), Tuple{String, Int}[])
            end
            push!(split_legends[legend].columns, (column_legend, item.n_entries))
            push!(legend_per_item, column_legend)
        end
    end

    filter!(((_, split_legend),) -> length(split_legend.columns) > 1, split_legends)
    if !isempty(split_legends)
        layout_meta(layout)[SPLIT_LEGENDS_KEY] = split_legends
    end
    return legend_per_item
end

# The number of the Plotly legends in a `layout`, which are numbered from 1 (see `plotly_legend`).
function n_layout_legends(layout::Layout)::Int
    n_legends = 0
    for key in keys(layout.fields)
        matched = match(r"^legend([0-9]*)$", String(key))
        if matched !== nothing
            legend_digits = matched[1]::AbstractString
            n_legends = max(n_legends, isempty(legend_digits) ? 1 : parse(Int, legend_digits))
        end
    end
    return n_legends
end

# Move the entries of each legend of the `layout` which is split into columns (see `add_legends_columns!`) from the
# `traces` to the Plotly legends of their columns, in the order Plotly shows them, and remove the record of the split.
# An entry is a trace of the legend which is shown in it, and whose name is one of the legend's labels.
function move_legend_entries!(traces::AbstractVector{<:GenericTrace}, layout::Layout)::Nothing
    meta = get(layout.fields, :meta, nothing)
    if meta === nothing || !haskey(meta, SPLIT_LEGENDS_KEY)
        return nothing
    end

    split_legends = pop!(meta, SPLIT_LEGENDS_KEY)::Dict{String, SplitLegend}
    if isempty(meta)
        delete!(layout.fields, :meta)
    end

    for (legend, split_legend) in split_legends
        legend_traces = GenericTrace[trace for trace in traces if get(trace.fields, :legend, "legend") == legend]
        entry_traces = GenericTrace[
            trace for trace in legend_traces if get(trace.fields, :showlegend, true) !== false &&
                get(trace.fields, :name, nothing) in split_legend.labels
        ]
        if is_plotly_reversed_legend(legend_traces, layout)
            reverse!(entry_traces)
        end
        columns = split_legend.columns
        @assert length(entry_traces) == sum(n_entries for (_, n_entries) in columns)
        n_moved_entries = 0
        for (column_legend, n_entries) in columns
            for trace in entry_traces[(n_moved_entries + 1):(n_moved_entries + n_entries)]
                trace[:legend] = column_legend
            end
            n_moved_entries += n_entries
        end
    end

    return nothing
end

# Whether Plotly shows the entries of a legend of these `traces` (all the traces whose legend it is) in reverse order.
# This is the default `traceorder` of Plotly, which reverses a legend holding a stacked bar, or a line filled to the
# previous one, so its entries are in the order of the stack.
function is_plotly_reversed_legend(traces::AbstractVector{<:GenericTrace}, layout::Layout)::Bool
    is_stacked_bars = get(layout.fields, :barmode, nothing) == "stack"
    for trace in traces
        if (is_stacked_bars && get(trace.fields, :type, nothing) == "bar") ||
           get(trace.fields, :fill, nothing) in ("tonextx", "tonexty")
            return true
        end
    end
    return false
end

"""
    set_layout_margins!(
        layout::Layout,
        figure_configuration::FigureConfiguration,
        sides_content::SidesContent,
    )::Nothing

Set each margin of the `layout` to how far the `sides_content` reaches on that side, plus that side's margin in the
`figure_configuration`. This must be called last, when the `sides_content` is complete.
"""
function set_layout_margins!(
    layout::Layout,
    figure_configuration::FigureConfiguration,
    sides_content::SidesContent,
)::Nothing
    margins = figure_configuration.margins
    layout[:margin][:l] = margins.left + ceil(Int, sides_content.left)
    layout[:margin][:r] = margins.right + ceil(Int, sides_content.right)
    top = max(sides_content.top, sides_content.top_names + sides_content.title_band)
    layout[:margin][:t] = margins.top + ceil(Int, top)
    layout[:margin][:b] = margins.bottom + ceil(Int, sides_content.bottom)
    return nothing
end

# The size of the plot's area in pixels which the configured margins leave in the figure (or in its free size, see
# `FREE_FIGURE_SIZE`), before the margins grow to hold the content of their sides.
function configured_plot_pixel_size(figure_configuration::FigureConfiguration)::GenericSize{Float32}
    margins = figure_configuration.margins
    free_size = FREE_FIGURE_SIZE[]
    return GenericSize{Float32}(;
        width = prefer_data(figure_configuration.size.width, free_size.width) - margins.left - margins.right,
        height = prefer_data(figure_configuration.size.height, free_size.height) - margins.top - margins.bottom,
    )
end

# Pixels which a graph spends along each screen axis, each with what it is (for an error message).
const PixelsSpent = GenericSize{Vector{Pair{String, Int}}}

# The pixels which a graph spends beside its data area along each screen axis, on annotations and dendograms. This
# doesn't depend on the plot's size. A graph spends nothing by default.
function data_overheads(::Graph)::PixelsSpent  # NOFLOSS
    return PixelsSpent(Pair{String, Int}[], Pair{String, Int}[])
end

# The pixels of the gaps within the data area of a graph along each screen axis, between groups of entries or between
# sub-graphs. This doesn't depend on the plot's size. A graph has no gaps by default.
function data_gaps(::Graph)::PixelsSpent  # NOFLOSS
    return PixelsSpent(Pair{String, Int}[], Pair{String, Int}[])
end

# The pixels of the `data_overheads` of a graph which are before its data area: left of it (the `width`) and above it
# (the `height`). The rest are right of it and below it. A graph spends nothing by default.
function data_leading_overheads(::Graph)::PixelSize  # NOFLOSS
    return PixelSize(0, 0)
end

# The part of the `data` area of a graph which its data is drawn in, by its final `layout`. By default, all of it.
function used_data_rectangle(::Graph, ::Layout, data::PixelRectangle)::PixelRectangle  # NOFLOSS
    return data
end

# The least size of the net data area of a graph: its data area less its `data_gaps`. By default this is the
# configured `minimal_net_data_size`.
function least_net_data_size(graph::Graph)::PixelSize  # NOFLOSS
    return graph.configuration.figure.minimal_net_data_size
end

# Build the layout of a `graph` at least twice: first only to find the final margins, then for the plot's size which
# these margins leave in the figure, which is the layout to use. The `build_layout` takes the graph to lay out and the
# plot's size in pixels, a `GenericSize{Float32}`. The figure's size is its configured `size`, or the size which holds
# its configured `data_size`, or else Plotly's default size, grown if needed to fit the least net data area. A
# configured size which doesn't fit it is an error. The second pass lays out a copy of the `graph` whose `size` holds
# the size derived from the `data_size`, if any. The resulting `GraphSizes` are kept in the figure configuration of the
# `graph`.
function finalize_layout(build_layout::Function, graph::Graph)::Layout  # NOFLOSS
    # The first pass only finds the margins, so its plot is at least large enough for the graph's overheads.
    figure_configuration = graph.configuration.figure
    overheads = data_overheads(graph)
    least_plot_size = least_plot_pixel_size(graph)
    configured_plot_size = configured_plot_pixel_size(figure_configuration)
    first_plot_size = GenericSize{Float32}(;
        width = max(configured_plot_size.width, least_plot_size.width),
        height = max(configured_plot_size.height, least_plot_size.height),
    )
    data_width = figure_configuration.data_size.width
    if data_width !== nothing
        first_plot_size.width = sum(last, overheads.width; init = 0) + data_width
    end
    data_height = figure_configuration.data_size.height
    if data_height !== nothing
        first_plot_size.height = sum(last, overheads.height; init = 0) + data_height
    end
    margins = layout_margins(build_layout(graph, first_plot_size))

    # The margins depend a little on the figure's size, which depends on the margins, so the passes repeat until the
    # margins settle (they do at once in practice).
    figure_size = fitting_figure_size(graph, margins)  # NOJET
    layout = build_layout(
        sized_graph(graph, figure_size),
        GenericSize{Float32}(;
            width = figure_size.width - margins[1] - margins[2],
            height = figure_size.height - margins[3] - margins[4],
        ),
    )
    for _ in 3:MAX_LAYOUT_PASSES
        final_margins = layout_margins(layout)
        if final_margins == margins
            break
        end
        margins = final_margins
        figure_size = fitting_figure_size(graph, margins)
        layout = build_layout(
            sized_graph(graph, figure_size),
            GenericSize{Float32}(;
                width = figure_size.width - margins[1] - margins[2],
                height = figure_size.height - margins[3] - margins[4],
            ),
        )
    end
    store_graph_sizes!(graph, layout, figure_size)
    return layout
end

# The most times a layout is built, while its margins don't settle.
const MAX_LAYOUT_PASSES = 4

# Add to the `pixel_patches` a scalar of this `name`, computed from the plot's length `L` in pixels along the `axis`
# (`"x"` or `"y"`). By default it is `1 / L`. With `entries` it is `entries / (part[1] * L + part[2] - gap_pixels)`: the
# data units per pixel of something which spans `entries` data units over its own part of the axis, which is
# `part[1] * L + part[2]` pixels, less the `gap_pixels` (e.g. the entries of a side of a heatmap, and its gaps).
function add_pixel_scalar!(
    pixel_patches::PixelPatches,
    name::AbstractString;
    axis::AbstractString,
    entries::Maybe{Real} = nothing,
    gap_pixels::Maybe{Integer} = nothing,
    part::Maybe{AbstractVector{<:Real}} = nothing,
)::Nothing
    scalar = Dict{String, Any}("axis" => axis)
    if entries !== nothing
        @assert gap_pixels !== nothing && part !== nothing
        scalar["entries"] = entries
        scalar["gap_pixels"] = gap_pixels
        scalar["part"] = part
    end
    pixel_patches.scalars[name] = scalar
    return nothing
end

# Add to the `pixel_patches` a patch which sets the field at the `path` to `base + rate * scalar`, element by element if
# these are vectors (whose `missing` elements stay `missing`). The `path` is that of a field of the `trace` (its index
# from 0), or else of the layout, as Plotly's `update` takes it (e.g. `"xaxis2.range"` or `"shapes[3].x0"`).
function add_pixel_patch!(
    pixel_patches::PixelPatches;
    trace::Maybe{Integer} = nothing,
    path::AbstractString,
    scalar::AbstractString,
    base::Any,
    rate::Any,
)::Nothing
    @assert haskey(pixel_patches.scalars, scalar)
    patch = Dict{String, Any}(Pair{String, Any}["path" => path, "scalar" => scalar, "base" => base, "rate" => rate])
    if trace !== nothing
        patch["trace"] = trace
    end
    push!(pixel_patches.patches, patch)
    return nothing
end

# The `base` and the `rate` of a value which is affine in a scalar, from its values (numbers, or vectors of numbers and
# `missing`) for two different values of the scalar.
function affine_coefficients(value_of::Function, scalar_1::Real, scalar_2::Real)::Tuple{Any, Any}
    return affine_coefficients_of(value_of(scalar_1), value_of(scalar_2), scalar_1, scalar_2)
end

# The `(base, rate)` of the values which are `value_1` at `scalar_1` and `value_2` at `scalar_2`. A function barrier for
# the types of the values.
function affine_coefficients_of(value_1::Any, value_2::Any, scalar_1::Real, scalar_2::Real)::Tuple{Any, Any}
    rate = (value_2 .- value_1) ./ (scalar_2 - scalar_1)  # NOJET
    base = value_1 .- rate .* scalar_1
    return (base, rate)
end

# Write the `pixel_patches` (unless they are `nothing`, or hold no patches) into the `meta` of the `layout` (see
# `PixelPatches`).
function set_layout_pixel_patches!(layout::Layout, pixel_patches::Maybe{PixelPatches})::Nothing
    if pixel_patches !== nothing && !isempty(pixel_patches.patches)
        layout_meta(layout)[SOME_GRAPHS_PIXELS_KEY] =
            Dict("scalars" => pixel_patches.scalars, "patches" => pixel_patches.patches)
    end
    return nothing
end

# The `meta` of the `layout`, which holds what the script needs, made empty if there is none yet. It is in the layout's
# fields, since indexing the layout would take the keys of a `Dict` as the path of a nested attribute.
function layout_meta(layout::Layout)::Dict{String, Any}
    return get!(layout.fields, :meta, Dict{String, Any}())
end

# The `graph`, or a copy of it whose figure `size` holds the dimensions of the `figure_size` which are given by its
# `data_size`. The copy shares everything else with the `graph`.
function sized_graph(graph::Graph, figure_size::PixelSize)::Graph  # NOFLOSS
    figure_configuration = graph.configuration.figure
    data_size = figure_configuration.data_size
    if data_size.width === nothing && data_size.height === nothing
        return graph
    end
    sized_figure_configuration = with_field(
        with_field(
            figure_configuration,
            :size,
            MaybePixelSize(;
                width = data_size.width === nothing ? figure_configuration.size.width : figure_size.width,
                height = data_size.height === nothing ? figure_configuration.size.height : figure_size.height,
            ),
        ),
        :data_size,
        MaybePixelSize(),
    )
    return Graph(graph.data, with_field(graph.configuration, :figure, sized_figure_configuration))
end

# A shallow copy of the `value` whose `field` is the `field_value` instead.
function with_field(value::T, field::Symbol, field_value::Any)::T where {T}
    return T((name == field ? field_value : getfield(value, name) for name in fieldnames(T))...)
end

# Keep the `GraphSizes` of the final `layout` of a `graph`, whose figure is of the `figure_size`, in its figure
# configuration.
function store_graph_sizes!(graph::Graph, layout::Layout, figure_size::PixelSize)::Nothing  # NOFLOSS
    overheads = data_overheads(graph)
    gaps = data_gaps(graph)
    least_plot_size = least_plot_pixel_size(graph)
    margins = layout_margins(layout)
    plot = PixelRectangle(;
        left = margins[1],
        top = margins[3],
        width = figure_size.width - margins[1] - margins[2],
        height = figure_size.height - margins[3] - margins[4],
    )
    leading_overheads = data_leading_overheads(graph)
    data = PixelRectangle(;
        left = plot.left + leading_overheads.width,
        top = plot.top + leading_overheads.height,
        width = plot.width - sum(last, overheads.width; init = 0),
        height = plot.height - sum(last, overheads.height; init = 0),
    )
    graph.configuration.figure.final_sizes = GraphSizes(;
        figure = figure_size,
        plot,
        data,
        used_data = used_data_rectangle(graph, layout, data),
        net_data = PixelSize(
            data.width - sum(last, gaps.width; init = 0),
            data.height - sum(last, gaps.height; init = 0),
        ),
        minimal = PixelSize(
            margins[1] + margins[2] + least_plot_size.width,
            margins[3] + margins[4] + least_plot_size.height,
        ),
    )
    return nothing
end

# The least size of the plot's area of a `graph`: its `data_overheads`, its `data_gaps` and its `least_net_data_size`.
function least_plot_pixel_size(graph::Graph)::PixelSize  # NOFLOSS
    overheads = data_overheads(graph)
    gaps = data_gaps(graph)
    least_net_size = least_net_data_size(graph)
    return PixelSize(
        sum(last, overheads.width; init = 0) + sum(last, gaps.width; init = 0) + least_net_size.width,
        sum(last, overheads.height; init = 0) + sum(last, gaps.height; init = 0) + least_net_size.height,
    )
end

# The size of the figure of a `graph` with the left, right, top and bottom `margins`: the configured one, or the one
# which holds the configured data size, or its free size (see `FREE_FIGURE_SIZE`) grown if needed to fit the least
# plot's size. A configured size which doesn't fit it is an error.
function fitting_figure_size(graph::Graph, margins::NTuple{4, Int})::PixelSize  # NOFLOSS
    figure_configuration = graph.configuration.figure
    overheads = data_overheads(graph)
    gaps = data_gaps(graph)
    least_net_size = least_net_data_size(graph)
    free_size = FREE_FIGURE_SIZE[]
    return PixelSize(
        fitting_figure_length(;
            length = figure_configuration.size.width,
            data_length = figure_configuration.data_size.width,
            default_length = free_size.width,
            margins = margins[1] + margins[2],
            overheads = overheads.width,
            gaps = gaps.width,
            least_net_length = least_net_size.width,
            field = "width",
        ),
        fitting_figure_length(;
            length = figure_configuration.size.height,
            data_length = figure_configuration.data_size.height,
            default_length = free_size.height,
            margins = margins[3] + margins[4],
            overheads = overheads.height,
            gaps = gaps.height,
            least_net_length = least_net_size.height,
            field = "height",
        ),
    )
end

# The left, right, top and bottom margins of a `layout`, in whole pixels.
function layout_margins(layout::Layout)::NTuple{4, Int}
    margin = layout[:margin]
    return (margin[:l], margin[:r], margin[:t], margin[:b])
end

# The length of a figure along one axis: the configured `length`, or the length which holds the configured
# `data_length` beside the `margins` and the `overheads`, or else the `default_length` grown if needed so that the
# `margins`, the `overheads` and the `gaps` leave the `least_net_length`. A configured length which doesn't leave it is
# an error, which lists what takes the space along the axis of the `field`.
function fitting_figure_length(;
    length::Maybe{Integer},
    data_length::Maybe{Integer},
    default_length::Integer,
    margins::Integer,
    overheads::AbstractVector{Pair{String, Int}},
    gaps::AbstractVector{Pair{String, Int}},
    least_net_length::Integer,
    field::AbstractString,
)::Int
    overheads_length = sum(last, overheads; init = 0)
    gaps_length = sum(last, gaps; init = 0)
    if data_length !== nothing
        if data_length < gaps_length + least_net_length
            throw(
                too_small_error(;
                    lines = ["too low graph.configuration.figure.data_size.$(field): $(data_length)"],
                    spent = gaps,
                    net_length = data_length - gaps_length,
                    least_net_length,
                    field,
                ),
            )
        end
        return margins + overheads_length + data_length
    end
    spent_length = margins + overheads_length + gaps_length
    if length === nothing
        return max(default_length, spent_length + least_net_length)
    end
    if length < spent_length + least_net_length
        throw(
            too_small_error(;
                lines = ["too low graph.configuration.figure.size.$(field): $(length)", "margins: $(margins)"],
                spent = vcat(overheads, gaps),
                net_length = length - spent_length,
                least_net_length,
                field,
            ),
        )
    end
    return length
end

# The error of a configured size which leaves a `net_length` less than the `least_net_length`, which starts with the
# `lines` and lists what was `spent` along the axis of the `field`.
function too_small_error(;
    lines::Vector{String},
    spent::AbstractVector{Pair{String, Int}},
    net_length::Integer,
    least_net_length::Integer,
    field::AbstractString,
)::ArgumentError
    for (name, pixels) in spent
        push!(lines, "$(name): $(pixels)")
    end
    push!(lines, "leave a net data $(field) of: $(net_length)")
    push!(lines, "which is less than: $(least_net_length)")
    return ArgumentError(join(lines, "\n"))
end

"""
    plotly_figure(trace::GenericTrace, layout::Layout)::PlotlyFigure
    plotly_figure(traces::AbstractVector{<:GenericTrace}, layout::Layout)::PlotlyFigure

Wrap a `trace` or a set of `traces` with the accompanying `layout` in a `PlotlyFigure`. The entries of a legend split
into columns (by [`place_side_panel!`](@ref)) are moved to the Plotly legends of their columns.
"""
function plotly_figure(trace::GenericTrace, layout::Layout)::PlotlyFigure
    purge_nulls!(trace.fields)
    purge_nulls!(layout.fields)
    move_legend_entries!([trace], layout)
    return Plot(trace, layout)
end

function plotly_figure(traces::AbstractVector{<:GenericTrace}, layout::Layout)::PlotlyFigure
    for trace in traces
        purge_nulls!(trace.fields)
    end
    purge_nulls!(layout.fields)
    move_legend_entries!(traces, layout)
    return Plot(traces, layout)
end

# Set the `uirevision` of the final `layout` of the figure of a `graph` (see `ui_revision`), unless it is a
# `StaticFigure`, which is drawn once.
function set_layout_ui_revision!(layout::Layout, graph::Graph, kind::FigureKind)::Nothing  # NOFLOSS
    if kind != StaticFigure
        layout[:uirevision] = ui_revision(graph, layout)
    end
    return nothing
end

# The revision of the view of the figure of a `graph` with its final `layout`: 16 hexadecimal digits of a hash of the
# graph's kind, its values orientation, its data, the scale of each of its axes, and the range of each axis of the
# `layout`. A browser which draws a new figure with the same revision keeps the user's zoom and the traces they hid.
function ui_revision(graph::Graph, layout::Layout)::String  # NOFLOSS
    context = SHA.SHA2_256_CTX()
    hash_content!(context, String(nameof(typeof(graph.data))))
    hash_content!(context, graph_values_orientation(graph))
    visit_graph_parts(graph.data, Base.IdSet()) do part
        Core.invokelatest(hash_graph_part!, context, part)
        return nothing
    end
    visit_graph_parts(graph.configuration, Base.IdSet()) do part
        if part isa AxisConfiguration
            hash_content!(context, part.scale)
        end
        return nothing
    end
    axis_keys = Symbol[key for (key, _) in pairs(layout) if occursin(r"^[xy]axis[0-9]*$", String(key))]
    # The keys are compared by a function of this package rather than with `by = String`. Julia's system image holds the
    # ordering of two `String` values only inferred, so a package's cache can't add its native code (see `dict_value`).
    for key in sort!(axis_keys; lt = (left, right) -> String(left) < String(right))
        axis = layout[key]
        hash_content!(context, String(key))
        hash_content!(context, dict_value(axis, :range))
        hash_content!(context, dict_value(axis, :autorange))
    end
    return bytes2hex(SHA.digest!(context))[1:16]
end

# The `uid` of a Plotly trace: 16 hexadecimal digits of a hash of what it draws. The `role` says what it draws (e.g.
# `"Line"`), the `item` which one of several (a category by its name, or a line, a series or a distribution by its index
# in the graph's data), and the `part` which of the item's traces it is (e.g. `"outline"`). A browser which draws a new
# figure with the same `uirevision` keeps what the user did to a trace (e.g. hid it) by its `uid`.
function trace_uid(
    role::AbstractString,
    item::Union{Nothing, AbstractString, Integer},
    part::Maybe{AbstractString},
)::String
    context = SHA.SHA2_256_CTX()
    hash_content!(context, role)
    hash_content!(context, item)
    hash_content!(context, part)
    return bytes2hex(SHA.digest!(context))[1:16]
end

# The orientation of the values of a `graph`, if it has one (e.g. bars). By default, it has none.
function graph_values_orientation(::Graph)::Maybe{ValuesOrientation}  # NOFLOSS
    return nothing
end

# Hash a leaf `part` of the data of a graph (see `visit_graph_parts`) whole. Some data holds a leaf of configuration
# (e.g. the colors of an annotation).
function hash_graph_part!(
    context::SHA.SHA2_256_CTX,
    part::Union{
        VectorTitledData,
        VectorOnlyData,
        VectorEntitiesData,
        ArrangementData,
        MatrixTitledData,
        MatrixEntitiesData,
        AxisConfiguration,
        ScaleConfiguration,
        ColorsConfiguration,
        SizesConfiguration,
        LegendConfiguration,
    },
)::Nothing
    hash_content!(context, part)
    return nothing
end

# Hash any other `part` of the data of a graph, except for the parts it holds, which the walk visits on their own.
function hash_graph_part!(context::SHA.SHA2_256_CTX, part::Any)::Nothing
    hash_content!(context, String(nameof(typeof(part))))
    for name in fieldnames(typeof(part))
        value = getfield(part, name)
        if !is_graph_part(value) && !(value isa AbstractVector && is_graph_part_type(eltype(value)))
            Core.invokelatest(hash_content!, context, value)
        end
    end
    return nothing
end

# Hash the content of a `value` of a graph (see `ui_revision`), starting with a tag of its kind, so that values of
# different kinds (or arrays of different sizes) don't hash alike.
function hash_content!(context::SHA.SHA2_256_CTX, ::Nothing)::Nothing
    SHA.update!(context, (UInt8('n'),))
    return nothing
end

function hash_content!(context::SHA.SHA2_256_CTX, value::Bool)::Nothing
    SHA.update!(context, (UInt8('b'), UInt8(value)))
    return nothing
end

function hash_content!(context::SHA.SHA2_256_CTX, value::Real)::Nothing
    SHA.update!(context, (UInt8('r'),))
    SHA.update!(context, reinterpret(NTuple{8, UInt8}, Float64(value)))
    return nothing
end

function hash_content!(context::SHA.SHA2_256_CTX, value::Enum)::Nothing
    SHA.update!(context, (UInt8('e'),))
    hash_content!(context, Integer(value))
    return nothing
end

function hash_content!(context::SHA.SHA2_256_CTX, value::AbstractString)::Nothing
    text = String(value)
    SHA.update!(context, (UInt8('s'),))
    hash_content!(context, ncodeunits(text))
    SHA.update!(context, codeunits(text))
    return nothing
end

function hash_content!(context::SHA.SHA2_256_CTX, value::Symbol)::Nothing
    hash_content!(context, String(value))
    return nothing
end

# A function (e.g. of a `HoverFormat`) adds only its tag. What it does is hashed by the rest of its struct.
function hash_content!(context::SHA.SHA2_256_CTX, ::Function)::Nothing
    SHA.update!(context, (UInt8('f'),))
    return nothing
end

# An array of plain bits (e.g. `Float32` values) is hashed by its bytes, whatever the type of the array (e.g. a
# `PyArray`). It is copied only if it isn't an `Array`. Strings are hashed by their text, even if they are plain bits.
function hash_content!(context::SHA.SHA2_256_CTX, array::AbstractArray)::Nothing
    SHA.update!(context, (UInt8('a'),))
    hash_content!(context, ndims(array))
    for axis_length in size(array)
        hash_content!(context, axis_length)
    end
    element_type = eltype(array)
    if isbitstype(element_type) && !(element_type <: AbstractString)
        bits_array = array isa Array ? array : collect(array)
        SHA.update!(context, reinterpret(UInt8, vec(bits_array)))
    else
        for element in array
            hash_content!(context, element)
        end
    end
    return nothing
end

# A named vector (e.g. a categorical palette) is hashed by its values and their names.
function hash_content!(context::SHA.SHA2_256_CTX, array::NamedArray)::Nothing  # NOT COMPILED
    hash_content!(context, array.array)
    for dimension in 1:ndims(array)
        hash_content!(context, collect(keys(array.dicts[dimension])))
    end
    return nothing
end

function hash_content!(context::SHA.SHA2_256_CTX, value::Tuple)::Nothing
    SHA.update!(context, (UInt8('t'),))
    hash_content!(context, length(value))
    for element in value
        hash_content!(context, element)
    end
    return nothing
end

function hash_content!(context::SHA.SHA2_256_CTX, pair::Pair)::Nothing
    SHA.update!(context, (UInt8('p'),))
    hash_content!(context, pair.first)
    hash_content!(context, pair.second)
    return nothing
end

# A dictionary (e.g. a categorical palette) is hashed in its order, which is the order of its legend.
function hash_content!(context::SHA.SHA2_256_CTX, dict::AbstractDict)::Nothing
    SHA.update!(context, (UInt8('d'),))
    hash_content!(context, length(dict))
    for (key, value) in dict
        hash_content!(context, key)
        hash_content!(context, value)
    end
    return nothing
end

# Any other value must be a struct of this package (e.g. a `HoverFormat`), which is hashed by its type and its fields.
function hash_content!(context::SHA.SHA2_256_CTX, value::Any)::Nothing
    if !is_graph_part(value)
        error("can't hash a value of the type: $(typeof(value))")  # UNTESTED
    end
    hash_content!(context, String(nameof(typeof(value))))
    for name in fieldnames(typeof(value))
        Core.invokelatest(hash_content!, context, getfield(value, name))
    end
    return nothing
end

function hash_content!(context::SHA.SHA2_256_CTX, hclust::Hclust)::Nothing
    hash_content!(context, "Hclust")
    hash_content!(context, hclust.merges)
    hash_content!(context, hclust.heights)
    hash_content!(context, hclust.order)
    hash_content!(context, hclust.linkage)
    return nothing
end

# Remove the `nothing` values (and the empty ones) from a `dict`, and from the dictionaries nested in it. A Plotly
# attribute object (e.g. a trace, the layout, or a `Shape` nested in a vector) counts as its dictionary of fields, which
# is changed in place, since PlotlyBase's own removal of keys splits them on `_` as paths of nested attributes.
function purge_nulls!(dict::AbstractDict)::Nothing
    for (_, value) in dict
        if value isa AbstractDict
            purge_nulls!(value)
        elseif value isa AbstractVector
            purge_vector_nulls!(value)
        end
    end
    filter!(is_kept_pair, dict)
    return nothing
end

# The values of the dictionaries above are of any type, so each call on a value is a dynamic call. Each lands on one of
# the functions below (a function barrier), so the code for each type of value is SomeGraphs' own, cached by its
# workloads, rather than the inferred-only code of a `Base` function.

function purge_vector_nulls!(vector::AbstractVector)::Nothing
    for nested in vector
        if nested isa AbstractDict
            purge_nulls!(nested)
        elseif nested isa PlotlyBase.AbstractPlotlyAttribute
            purge_nulls!(nested.fields)
        end
    end
    return nothing
end

function is_kept_pair(pair::Pair)::Bool
    value = pair.second
    if value === nothing
        return false
    elseif value isa AbstractDict
        return !is_empty_dict(value)
    elseif value isa AbstractVector
        return !is_null_vector(value)
    elseif value isa Tuple
        return !is_null_tuple(value)
    else
        return true
    end
end

function is_empty_dict(dict::AbstractDict)::Bool
    return isempty(dict)
end

function is_null_vector(vector::AbstractVector)::Bool
    return isempty(vector) || all(isnothing, vector)
end

function is_null_tuple(tuple::Tuple)::Bool
    return all(isnothing, tuple)
end

"""
    axis_ticks_prefix(scale_configuration::ScaleConfiguration)::Maybe{AbstractString}

Return the prefix for the ticks of a `scale_configuration`.
"""
function axis_ticks_prefix(scale_configuration::ScaleConfiguration)::Maybe{AbstractString}
    if scale_configuration.log_base == Log10Base
        # A `Log10Base` scale is shown on a Plotly log axis, whose ticks need no prefix.
        @assert false
    elseif scale_configuration.log_base == Log2Base
        return "<sub>2</sub>"
    else
        @assert scale_configuration.log_base === nothing
        return nothing
    end
end

"""
    axis_ticks_suffix(scale_configuration::ScaleConfiguration)::Maybe{AbstractString}

Return the suffix for the ticks of a `scale_configuration`.
"""
function axis_ticks_suffix(scale_configuration::ScaleConfiguration)::Maybe{AbstractString}
    if scale_configuration.percent
        return "<sub>%</sub>"
    else
        return nothing
    end
end

# The Plotly `tickformat` of a linear `scale_configuration`, showing its `ticks_digits` (if any).
function axis_ticks_format(scale_configuration::ScaleConfiguration)::Maybe{AbstractString}
    if scale_configuration.ticks_digits === nothing
        return nothing
    else
        return ".$(scale_configuration.ticks_digits)f"
    end
end

# The powers of 10 which Plotly labels without an SI prefix on a log axis (from 0.001 to 1000), as exponents.
const PLAIN_LOG_TICKS_EXPONENTS = -3:3

# The Plotly `labelalias` of a log axis of the `scale_configuration`, showing its `ticks_digits` (if any). Each key is
# the label Plotly gives a power of 10 without an SI prefix, with the ticks suffix. It maps to the same power with the
# digits. Powers which the digits can't show (e.g. 0.001 with 2 digits) keep their labels.
function log_axis_ticks_aliases(scale_configuration::ScaleConfiguration)::Maybe{Dict{String, String}}
    ticks_digits = scale_configuration.ticks_digits
    if ticks_digits === nothing
        return nothing
    end
    suffix = something(axis_ticks_suffix(scale_configuration), "")
    return Dict{String, String}(
        decimal_text(exp10(exponent), max(0, -exponent)) * suffix =>
            decimal_text(exp10(exponent), ticks_digits) * suffix for
        exponent in PLAIN_LOG_TICKS_EXPONENTS if exponent >= -ticks_digits
    )
end

"""
    scale_axis_value(scale_configuration::ScaleConfiguration, value::Real; clamp::Bool = true)::Float64
    scale_axis_value(scale_configuration::ScaleConfiguration, value::Nothing; clamp::Bool = true)::Nothing

Scale a single `value` according to the `scale_configuration`. This deals with log scales and percent scaling. By
default, `clamp` the values to a specified explicit range.
"""
function scale_axis_value(scale_configuration::ScaleConfiguration, value::Real; clamp::Bool = true)::Float64
    if clamp
        scale_minimum = scale_configuration.minimum
        if scale_minimum !== nothing && value < scale_minimum
            value = scale_minimum
        end
        scale_maximum = scale_configuration.maximum
        if scale_maximum !== nothing && value > scale_maximum
            value = scale_maximum
        end
    end

    if scale_configuration.percent
        scale = 100.0
    else
        scale = 1.0
    end

    offset = scale_configuration.log_regularization

    if scale_configuration.log_base === Log10Base
        return log10((value + offset) * scale)
    elseif scale_configuration.log_base === Log2Base
        return log2((value + offset) * scale)
    else
        @assert scale_configuration.log_base === nothing
        return value * scale + offset
    end
end

function scale_axis_value(::ScaleConfiguration, ::Nothing; clamp::Bool = true)::Nothing  # NOLINT
    return nothing
end

"""
    scale_axis_values(
        scale_configuration::ScaleConfiguration,
        values::AbstractVector{<:Maybe{Real}};
        clamp::Bool = true,
        copy::Bool = false,
    )::AbstractVector{<:Maybe{AbstractFloat}}
    scale_axis_values(
        scale_configuration::ScaleConfiguration,
        values::AbstractMatrix{<:Maybe{Real}};
        clamp::Bool = true,
        copy::Bool = false,
    )::AbstractMatrix{<:Maybe{AbstractFloat}}
    scale_axis_values(
        scale_configuration::ScaleConfiguration,
        values::Nothing;
        clamp::Bool = true,
        copy::Bool = false,
    )::Nothing

Scale a vector (or a matrix) of `values` according to the `scale_configuration`. This deals with log scales and percent
scaling. By default, `clamp` the values to a specified explicit range. If `copy` we always return a copy of the data (so
it can be safely modified further without impacting the original data). If the `values` are `nothing`, so is the
result. Scaled (or copied) values are `Float32`; values which need no scaling (and no copy) are returned as given.
"""
function scale_axis_values(
    ::ScaleConfiguration,
    ::Nothing;
    clamp::Bool = true,  # NOLINT
    copy::Bool = false,  # NOLINT
)::Nothing
    return nothing  # UNTESTED
end

function scale_axis_values(
    scale_configuration::ScaleConfiguration,
    values::AbstractVector{<:Maybe{Real}};
    clamp::Bool = true,
    copy::Bool = false,
)::AbstractVector{<:Maybe{AbstractFloat}}
    if !scale_configuration.percent &&
       scale_configuration.log_base === nothing &&
       scale_configuration.minimum === nothing &&
       scale_configuration.maximum === nothing
        return copy || values isa AbstractArray{<:Maybe{Integer}} ? floatify.(values) : values
    else
        function scale(value)
            scaled_value = scale_axis_value(scale_configuration, value; clamp)
            return scaled_value === nothing ? nothing : Float32(scaled_value)
        end
        return scale.(values)
    end
end

function scale_axis_values(
    scale_configuration::ScaleConfiguration,
    values::AbstractMatrix{<:Maybe{Real}};
    clamp::Bool = true,
    copy::Bool = false,
)::AbstractMatrix{<:Maybe{AbstractFloat}}
    if !scale_configuration.percent &&
       scale_configuration.log_base === nothing &&
       scale_configuration.minimum === nothing &&
       scale_configuration.maximum === nothing
        return copy || values isa AbstractArray{<:Maybe{Integer}} ? floatify.(values) : values
    else
        function scale(value)
            scaled_value = scale_axis_value(scale_configuration, value; clamp)
            return scaled_value === nothing ? nothing : Float32(scaled_value)
        end
        return scale.(values)
    end
end

"""
    plotly_axis_value(scale_configuration::ScaleConfiguration, scaled_value::Real; is_plotly_log::Bool)::Real
    plotly_axis_value(scale_configuration::ScaleConfiguration, scaled_value::Nothing; is_plotly_log::Bool)::Nothing

Convert a single `scaled_value` (as returned by [`scale_axis_value`](@ref)) to the coordinate Plotly expects. If
`is_plotly_log`, a `Log10Base` axis is a Plotly log axis (see [`set_layout_axis!`](@ref)), which expects the real (not
log) value. Otherwise, this returns the scaled value.
"""
function plotly_axis_value(scale_configuration::ScaleConfiguration, scaled_value::Real; is_plotly_log::Bool)::Real
    if is_plotly_log && scale_configuration.log_base === Log10Base
        return exp10(scaled_value)
    else
        return scaled_value
    end
end

function plotly_axis_value(::ScaleConfiguration, ::Nothing; is_plotly_log::Bool)::Nothing  # NOLINT
    return nothing
end

"""
    plotly_axis_values(
        scale_configuration::ScaleConfiguration,
        scaled_values::AbstractVector{<:Maybe{Real}};
        is_plotly_log::Bool,
    )::AbstractVector{<:Maybe{Real}}

Convert a vector of `scaled_values` (as returned by [`scale_axis_values`](@ref)) to the coordinates Plotly expects. See
[`plotly_axis_value`](@ref).
"""
function plotly_axis_values(
    scale_configuration::ScaleConfiguration,
    scaled_values::AbstractVector{<:Maybe{Real}};
    is_plotly_log::Bool,
)::AbstractVector{<:Maybe{Real}}
    if is_plotly_log && scale_configuration.log_base === Log10Base
        return plotly_axis_value.(Ref(scale_configuration), scaled_values; is_plotly_log)
    else
        return scaled_values
    end
end

function floatify(::Nothing)::Nothing
    return nothing
end

function floatify(value::Real)::Float32
    return Float32(value)
end

"""
    final_scaled_range(
        implicit_scaled_range::Union{Range, MaybeRange},
        scale_configuration::ScaleConfiguration
    )::Range
    final_scaled_range(
        implicit_scaled_range::Union{Range, MaybeRange},
        axis_configuration::AxisConfiguration
    )::Range

Compute the final range given the `implicit_scaled_range` computed from the values and the explicit `minimum` and
`maximum` of the `scale_configuration` (of the `axis_configuration`). The plot spans exactly this range.
"""
function final_scaled_range(implicit_scaled_range::MaybeRange, scale_configuration::ScaleConfiguration)::Range
    @assert implicit_scaled_range.minimum !== nothing
    @assert implicit_scaled_range.maximum !== nothing
    return final_scaled_range(  # NOJET
        Range(; minimum = implicit_scaled_range.minimum, maximum = implicit_scaled_range.maximum),
        scale_configuration,
    )
end

function final_scaled_range(implicit_scaled_range::Range, scale_configuration::ScaleConfiguration)::Range
    explicit_scaled_minimum, explicit_scaled_maximum = scale_axis_values(
        scale_configuration,
        [scale_configuration.minimum, scale_configuration.maximum];
        clamp = false,
    )
    explicit_scaled_range = MaybeRange(; minimum = explicit_scaled_minimum, maximum = explicit_scaled_maximum)

    return Range(;
        minimum = prefer_data(explicit_scaled_range.minimum, implicit_scaled_range.minimum),
        maximum = prefer_data(explicit_scaled_range.maximum, implicit_scaled_range.maximum),
    )
end

function final_scaled_range(
    implicit_scaled_range::Union{Range, MaybeRange},
    axis_configuration::AxisConfiguration,
)::Range
    return final_scaled_range(implicit_scaled_range, axis_configuration.scale)
end

# The scaled 0 of a `scale_configuration`, or `nothing` if it is a log scale, which can't show 0.
function scaled_zero(scale_configuration::ScaleConfiguration)::Maybe{Float32}
    if scale_configuration.log_base !== nothing
        return nothing
    else
        return Float32(scale_axis_value(scale_configuration, 0; clamp = false))
    end
end

# The (scaled) `range` of an axis with a `scale_configuration`, widened to include its 0, for the line of the other axis
# at a `ZeroPosition`. An explicit bound of the scale wins, and a log scale can't show 0, so these leave it as is.
function zero_forced_range(range::Range, scale_configuration::ScaleConfiguration)::Range
    zero = scaled_zero(scale_configuration)
    if zero === nothing
        return range
    else
        return Range(;
            minimum = scale_configuration.minimum === nothing ? min(range.minimum, zero) : range.minimum,
            maximum = scale_configuration.maximum === nothing ? max(range.maximum, zero) : range.maximum,
        )
    end
end

# Where the line of the `field` axis of a graph, with an `axis_configuration`, is drawn across the other axis, or
# `nothing` for an `EdgePosition`. The other axis has an `other_axis_configuration`, spans the (scaled) `other_range`
# (which includes the 0 of a `ZeroPosition` if it can, see `zero_forced_range`), and is at least
# `other_least_pixel_length` pixels long. The `fraction` places the line in the plot. The `least_offset` is its distance
# in pixels from the plot's edge in the least plot, a lower bound which doesn't depend on the plot's size. The `value`
# is where the line is, in the (scaled) values of the other axis.
function axis_line_place(
    axis_configuration::AxisConfiguration;
    field::AbstractString,
    other_axis_configuration::AxisConfiguration,
    other_range::Range,
    other_least_pixel_length::Real,
)::Maybe{@NamedTuple{fraction::Float32, least_offset::Float32, value::Float32}}
    position = axis_configuration.position
    if position == EdgePosition
        return nothing
    elseif position == MinimumPosition
        value = other_range.minimum
    elseif position == ZeroPosition
        zero = scaled_zero(other_axis_configuration.scale)
        if zero !== nothing && other_range.minimum <= zero <= other_range.maximum
            value = zero
        else
            value = other_range.minimum
        end
    elseif position == ValuePosition
        position_value = axis_configuration.position_value
        @assert position_value !== nothing
        value = scale_axis_value(other_axis_configuration.scale, position_value; clamp = false)::Float64
    else
        @assert false
    end

    span = other_range.maximum - other_range.minimum
    fraction = span > 0 ? (value - other_range.minimum) / span : 0.0
    if !(0 <= fraction <= 1)
        throw(
            ArgumentError(
                "invalid graph.configuration.$(field).position_value: $(axis_configuration.position_value)\n" *
                "is outside the range of the other axis",
            ),
        )
    end
    return (;
        fraction = Float32(fraction),
        least_offset = Float32(fraction * other_least_pixel_length),
        value = Float32(value),
    )
end

"""
    validate_numeric_values(
        context::ValidationContext,
        field::AbstractString,
        values::Maybe{AbstractVector};
        is_required::Bool = false,
    )::Nothing

Validate that the `values` of a [`VectorTitledData`](@ref SomeGraphs.SomeGraphsSchema.VectorTitledData) `field` are
numeric and finite (if specified, or at all if `is_required`).
"""
function validate_numeric_values(
    context::ValidationContext,
    field::AbstractString,
    values::Maybe{AbstractVector};
    is_required::Bool = false,
)::Nothing
    if values === nothing
        if is_required
            throw(ArgumentError("must specify $(location(context)).$(field)"))
        end
    elseif !(values isa AbstractArray{<:Real})
        throw(ArgumentError("non-numeric $(location(context)).$(field)"))
    else
        validate_vector_is_finite(context, field, values)
    end
    return nothing
end

"""
    numeric_values(values_data::Union{VectorTitledData, VectorOnlyData})::Maybe{AbstractVector{<:Real}}

The values of a [`VectorTitledData`](@ref SomeGraphs.SomeGraphsSchema.VectorTitledData) or a
[`VectorOnlyData`](@ref SomeGraphs.SomeGraphsSchema.VectorOnlyData) which was validated to be numeric.
"""
function numeric_values(values_data::Union{VectorTitledData, VectorOnlyData})::Maybe{AbstractVector{<:Real}}
    values = values_data.vector
    @assert values === nothing || values isa AbstractVector{<:Real}
    return values
end

"""
    entities_hovers(
        entities::VectorEntitiesData;
        names_title::Maybe{AbstractString} = nothing,
    )::Maybe{AbstractVector{<:AbstractString}}

The hover to show for each of the `entities`: its name, followed by whatever its `hovers` say in addition to it. The
name is titled by the `names_title` (if any), as `title: name`. This is the title of the axis the entities are laid out
along, or the `points_title` of the graph's configuration. This is `nothing` if the entities have neither names nor
hovers.
"""
function entities_hovers(
    entities::VectorEntitiesData;
    names_title::Maybe{AbstractString} = nothing,
)::Maybe{AbstractVector{<:AbstractString}}
    names = entities.names
    if names !== nothing && names_title !== nothing
        names = "$(names_title): " .* names
    end
    return joined_hovers(names, hover_lines_texts(entities.hover_lines))
end

"""
    joined_hovers(parts::Maybe{AbstractVector{<:AbstractString}}...)::Maybe{AbstractVector{<:AbstractString}}

The hover of each entity whose hover is made of several `parts` (e.g. the hover of a series and the hovers of its bars),
joined by `<br>` in the order given. A part which is `nothing` is skipped. A line which an earlier part already has is
not repeated. This is `nothing` if all the parts are.
"""
Base.@nospecializeinfer function joined_hovers(
    @nospecialize(parts::Maybe{AbstractVector{<:AbstractString}}...),
)::Maybe{AbstractVector{<:AbstractString}}
    joined = nothing
    for part in parts
        if part !== nothing
            joined = joined === nothing ? part : joined_hovers_pair(joined, part)
        end
    end
    return joined
end

# The hovers of the `joined` parts, each joined with the hover of the next `part` (see `joined_hovers`). A function
# barrier for their types.
function joined_hovers_pair(
    joined::AbstractVector{<:AbstractString},
    part::AbstractVector{<:AbstractString},
)::Vector{String}
    @assert length(part) == length(joined)
    return String[joined_hover(joined[index], part[index]) for index in eachindex(part)]
end

# The `first_hover` followed by the (non-empty) lines of the `second_hover` which it doesn't already have.
function joined_hover(first_hover::AbstractString, second_hover::AbstractString)::AbstractString
    first_lines = split(first_hover, "<br>")
    added_lines = String[line for line in split(second_hover, "<br>") if !isempty(line) && !(line in first_lines)]
    if isempty(added_lines)
        return first_hover
    elseif isempty(first_hover)
        return join(added_lines, "<br>")
    else
        return first_hover * "<br>" * join(added_lines, "<br>")
    end
end

"""
    shared_values_title(
        context::ValidationContext,
        field::AbstractString,
        role::AbstractString,
        values_datas::AbstractVector{VectorTitledData},
    )::Maybe{AbstractString}

The title shared by the `values_datas` of the `role` of the entries of a `field` (e.g., the `x` of each of the `lines`):
the one non-`nothing` title among them. Two different titles are an error.
"""
function shared_values_title(
    context::ValidationContext,
    field::AbstractString,
    role::AbstractString,
    values_datas::AbstractVector{VectorTitledData},
)::Maybe{AbstractString}
    title = nothing
    title_index = 0
    for (index, values_data) in enumerate(values_datas)
        entry_title = values_data.title
        if entry_title !== nothing
            if title === nothing
                title = entry_title
                title_index = index
            elseif entry_title != title
                throw(
                    ArgumentError(
                        "conflicting $(location(context)).$(field)[$(index)].$(role).title: $(entry_title)\n" *
                        "is different from $(location(context)).$(field)[$(title_index)].$(role).title: $(title)",
                    ),
                )
            end
        end
    end
    return title
end

"""
    masked_values(
        values::Maybe{AbstractVector},
        mask::Maybe{Union{AbstractVector{Bool}, BitVector}},
        order::Maybe{AbstractVector{<:Integer}},
    )::Maybe{AbstractVector}

Reorder the `values` by the `order` (if any) and keep only the entries whose `mask` is true (if any). The result is
shorter than the input when a mask is given.
"""
function masked_values(::Nothing, ::Any, ::Any)::Any
    return nothing
end

function masked_values(::Nothing, ::Nothing, ::Any)::Nothing
    return nothing
end

function masked_values(values::AbstractVector{T}, ::Nothing, ::Nothing)::AbstractVector{T} where {T}
    return values
end

function masked_values(
    values::AbstractVector{T},
    ::Nothing,
    order::AbstractVector{<:Integer},
)::AbstractVector{T} where {T}
    return values[order]
end

# Not inlined into the method below, which calls it, so the code a dynamic call needs is cached with native code.
@noinline function masked_values(
    values::AbstractVector{T},
    mask::Union{AbstractVector{Bool}, BitVector},
    ::Nothing,
)::AbstractVector{T} where {T}
    return values[mask]  # NOJET
end

function masked_values(
    values::AbstractVector{T},
    mask::Union{AbstractVector{Bool}, BitVector},
    order::AbstractVector{<:Integer},
)::AbstractVector{T} where {T}
    return masked_values(values[order], mask[order], nothing)
end

"""
    scale_size_values(
        sizes_configuration::SizesConfiguration,
        values::Maybe{AbstractVector{<:Real}},
        mask::Maybe{Union{AbstractVector{Bool}, BitVector}} = nothing,
    )::Maybe{AbstractVector{<:Real}}

Scale a vector of `values` according to `sizes_configuration`. The `mask` (if any) marks the shown entities; the hidden
ones are left out of the implicit range of the sizes unless the scale `include_hidden` is set.
"""
function scale_size_values(
    sizes_configuration::SizesConfiguration,
    values::Maybe{AbstractVector{<:Real}},
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}} = nothing,
)::Maybe{AbstractVector{<:Real}}
    if values === nothing
        return nothing
    end

    sizes_mapping = SizesMapping(sizes_configuration, values, mask)

    scale_configuration = sizes_configuration.scale
    if scale_configuration.minimum !== nothing
        values = max.(values, scale_configuration.minimum)
    end
    if scale_configuration.maximum !== nothing
        values = min.(values, scale_configuration.maximum)
    end

    scaled_values = scale_axis_values(scale_configuration, values; clamp = false)
    @assert scaled_values !== nothing

    return pixel_sizes(sizes_mapping, scaled_values)
end

# How the scaled values of sizes map to pixel sizes, for a specific sizes data.
struct SizesMapping
    sizes_configuration::SizesConfiguration
    minimum_value::Float32
    scaled_minimum_value::Float32
    scaled_maximum_value::Float32
    is_single_value::Bool
    is_minimum_clamped::Bool
    is_maximum_clamped::Bool
end

function SizesMapping(
    sizes_configuration::SizesConfiguration,
    values::AbstractVector{<:Real},
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}},
)::SizesMapping
    scale_configuration = sizes_configuration.scale
    ranged_values = range_values(scale_configuration, values, mask)

    # Validation rejects non-finite data, so reaching here means some validation was skipped or is incomplete.
    @assert all(isfinite, ranged_values) "non-finite value in the sizes range"

    if scale_configuration.minimum !== nothing
        minimum_value = scale_configuration.minimum
        is_minimum_clamped = any(<(minimum_value), values)
    else
        minimum_value = minimum(ranged_values)
        is_minimum_clamped = false
    end

    if scale_configuration.maximum !== nothing
        maximum_value = scale_configuration.maximum
        is_maximum_clamped = any(>(maximum_value), values)
    else
        maximum_value = maximum(ranged_values)
        is_maximum_clamped = false
    end

    is_single_value = maximum_value == minimum_value
    if is_single_value
        maximum_value += 1
    end

    return SizesMapping(
        sizes_configuration,
        minimum_value,
        scale_axis_value(scale_configuration, minimum_value; clamp = false),
        scale_axis_value(scale_configuration, maximum_value; clamp = false),
        is_single_value,
        is_minimum_clamped,
        is_maximum_clamped,
    )
end

function pixel_size(sizes_mapping::SizesMapping, scaled_value::Real)::Real
    sizes_configuration = sizes_mapping.sizes_configuration
    return sizes_configuration.smallest +
           sizes_configuration.span * (scaled_value - sizes_mapping.scaled_minimum_value) /
           (sizes_mapping.scaled_maximum_value - sizes_mapping.scaled_minimum_value)
end

# The pixel size of each of the `scaled_values`. A function barrier for their type.
function pixel_sizes(sizes_mapping::SizesMapping, scaled_values::AbstractVector{<:Real})::Vector{Float32}
    return Float32[pixel_size(sizes_mapping, scaled_value) for scaled_value in scaled_values]
end

"""
    @kwdef struct SizesLegendEntry
        value::Float32
        pixel_size::Float32
        label::String
    end

An entry of the legend of sizes. The `value` includes the `log_regularization` (if any). It is drawn with a symbol of
the `pixel_size`, labeled by the `label`. The `label` shows the value the way the ticks of an axis with the same scale
do: the value for a linear or a `Log10Base` scale, and the log value (the power) for a `Log2Base` scale.
"""
@kwdef struct SizesLegendEntry
    value::Float32
    pixel_size::Float32
    label::String
end

# The minimal difference in pixels between the sizes of consecutive entries of the legend of sizes.
const SIZES_LEGEND_MINIMAL_PIXELS_GAP = 1

# The maximal number of entries in the legend of sizes (not counting the ends added for clamped values).
const SIZES_LEGEND_MAXIMAL_ENTRIES = 6

# The minimal number of entries in the legend of sizes, unless even the next finer candidate has sizes too close.
const SIZES_LEGEND_MINIMAL_ENTRIES = 3

"""
    sizes_legend_entries(
        sizes_configuration::SizesConfiguration,
        values::AbstractVector{<:Real},
        mask::Maybe{Union{AbstractVector{Bool}, BitVector}} = nothing,
    )::AbstractVector{SizesLegendEntry}

The entries of the legend of the sizes `values`, as mapped by the `sizes_configuration` (see
[`scale_size_values`](@ref)).

The entries are "nice" values, chosen the way ticks are. For a linear scale these are multiples of a step of 1, 2 or 5
times a power of 10. For a `Log10Base` scale these are the digits, or 1, 2 and 5, or the powers of 10 (or of 100 etc.).
If the range is too small for these, it uses linear steps instead. For a `Log2Base` scale, these are linear steps of the
log values. This uses the finest step whose entries are at least 1 pixel apart, with no more than 6 entries. If that
gives fewer than 3 entries, it uses the next finer step instead, if its entries are at least 1 pixel apart (it has at
most 8 entries). If fewer than 2 such values fit in the range, the entries are the ends of the range. If all the values
are the same, there is a single entry.

If a value was clamped to the `minimum` (or `maximum`) of the scale, the end of the legend is at that value, with a
"\u2264 " (or "\u2265 ") prefix. It replaces the nearest entry if that is less than 1 pixel away, and is added to the
entries otherwise.
"""
function sizes_legend_entries(
    sizes_configuration::SizesConfiguration,
    values::AbstractVector{<:Real},
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}} = nothing,
)::AbstractVector{SizesLegendEntry}
    sizes_mapping = SizesMapping(sizes_configuration, values, mask)
    scale_configuration = sizes_configuration.scale

    if sizes_mapping.is_single_value
        scaled_value = sizes_mapping.scaled_minimum_value
        places = single_value_places(legend_value(scale_configuration, scaled_value))
        return [sizes_legend_entry(sizes_mapping, scaled_value, places)]
    end

    candidates = sizes_legend_candidates(sizes_mapping)
    chosen_index = nothing
    for (index, candidate) in enumerate(candidates)
        if length(candidate) < 2
            break  # UNTESTED
        end
        if length(candidate) <= SIZES_LEGEND_MAXIMAL_ENTRIES && is_sizes_legend_distinct(sizes_mapping, candidate)
            chosen_index = index
            break
        end
    end

    # Too few entries say little about the range, so the next finer candidate is used instead, if its sizes are
    # distinct. It has at most 8 entries, so it isn't held to the maximal number of entries.
    if chosen_index !== nothing &&
       chosen_index > 1 &&
       length(candidates[chosen_index]) < SIZES_LEGEND_MINIMAL_ENTRIES &&
       is_sizes_legend_distinct(sizes_mapping, candidates[chosen_index - 1])
        chosen_index -= 1
    end

    chosen = chosen_index === nothing ? nothing : candidates[chosen_index]

    # Too few nice values fit in the range, so show its ends, rounded to the decimal place of their difference.
    if chosen === nothing
        difference =  # UNTESTED
            legend_value(scale_configuration, sizes_mapping.scaled_maximum_value) -
            legend_value(scale_configuration, sizes_mapping.scaled_minimum_value)
        places = max(0, -floor(Int, log10(difference)))  # UNTESTED
        minimum_entry = (sizes_mapping.scaled_minimum_value, places)  # UNTESTED
        chosen = [minimum_entry, (sizes_mapping.scaled_maximum_value, places)]  # UNTESTED
    end

    entries =
        SizesLegendEntry[sizes_legend_entry(sizes_mapping, scaled_value, places) for (scaled_value, places) in chosen]

    if sizes_mapping.is_minimum_clamped
        clamp_sizes_legend_end!(;
            entries,
            sizes_mapping,
            scaled_value = sizes_mapping.scaled_minimum_value,
            places = chosen[1][2],
            prefix = "\u2264 ",
            is_first = true,
        )
    end
    if sizes_mapping.is_maximum_clamped
        clamp_sizes_legend_end!(;
            entries,
            sizes_mapping,
            scaled_value = sizes_mapping.scaled_maximum_value,
            places = chosen[end][2],
            prefix = "\u2265 ",
            is_first = false,
        )
    end

    return entries
end

# Whether the sizes of the entries of a `candidate` of the legend of sizes are distinct: each is at least 1 pixel more
# than the previous one.
function is_sizes_legend_distinct(sizes_mapping::SizesMapping, candidate::AbstractVector{Tuple{Float64, Int}})::Bool
    pixel_sizes = Float32[pixel_size(sizes_mapping, scaled_value) for (scaled_value, _) in candidate]
    return minimum(diff(pixel_sizes)) >= SIZES_LEGEND_MINIMAL_PIXELS_GAP
end

# The candidate entries of the legend of sizes, from the finest to the coarsest. Each is a vector of the scaled values
# of the entries, and the number of decimal places to show for each. The values are `Float64`, like Plotly's ticks,
# since their labels are printed from them.
function sizes_legend_candidates(sizes_mapping::SizesMapping)::AbstractVector{<:AbstractVector{Tuple{Float64, Int}}}
    scale_configuration = sizes_mapping.sizes_configuration.scale
    scaled_minimum = sizes_mapping.scaled_minimum_value
    scaled_maximum = sizes_mapping.scaled_maximum_value

    if scale_configuration.log_base === Log10Base
        # Within less than a decade, linear steps of the real values are nicer (as Plotly does for its log axes).
        if scaled_maximum - scaled_minimum >= 1
            return log10_candidates(scaled_minimum, scaled_maximum)
        end
        linear_candidates = linear_candidates_of(exp10(scaled_minimum), exp10(scaled_maximum))
        return Vector{Tuple{Float64, Int}}[
            Tuple{Float64, Int}[(log10(value), places) for (value, places) in candidate] for
            candidate in linear_candidates
        ]
    else
        # Linear steps of the scaled values: the values themselves, or the log values of a `Log2Base` scale.
        return linear_candidates_of(scaled_minimum, scaled_maximum)
    end
end

# Candidates of multiples of steps of 1, 2 or 5 times a power of 10, in a range, from the finest to the coarsest (until
# there are less than 2 multiples in the range).
function linear_candidates_of(
    minimum_value::Real,
    maximum_value::Real,
)::AbstractVector{<:AbstractVector{Tuple{Float64, Int}}}
    candidates = Vector{Tuple{Float64, Int}}[]
    power = floor(Int, log10(maximum_value - minimum_value)) - 3
    while true
        for multiplier in (1, 2, 5)
            step = multiplier * exp10(power)
            # The ends of the range are `Float32`, so a multiple within their precision counts as in the range.
            first_index = ceil(Int, (minimum_value - eps(Float32(minimum_value))) / step)
            last_index = floor(Int, (maximum_value + eps(Float32(maximum_value))) / step)
            if last_index - first_index + 1 < 2
                return candidates
            end
            places = max(0, -power)
            push!(candidates, Tuple{Float64, Int}[(index * step, places) for index in first_index:last_index])
        end
        power += 1
    end
end

# Candidates of "nice" values of a `Log10Base` scale (the digits, then 1, 2 and 5, then the powers of 10, then of 100,
# etc.) in a range of log values, from the finest to the coarsest (until there are less than 2 values in the range).
function log10_candidates(
    scaled_minimum::Real,
    scaled_maximum::Real,
)::AbstractVector{<:AbstractVector{Tuple{Float64, Int}}}
    candidates = Vector{Tuple{Float64, Int}}[]
    first_power = floor(Int, scaled_minimum)
    last_power = ceil(Int, scaled_maximum)

    for multipliers in ((1, 2, 3, 4, 5, 6, 7, 8, 9), (1, 2, 5))
        candidate = Tuple{Float64, Int}[  # NOJET
            (log10(multiplier) + power, max(0, -power)) for power in first_power:last_power for
            multiplier in multipliers if scaled_minimum - 1e-9 <= log10(multiplier) + power <= scaled_maximum + 1e-9
        ]
        push!(candidates, candidate)
    end

    for powers_step in Iterators.countfrom(1)
        candidate = Tuple{Float64, Int}[
            (Float64(power), max(0, -power)) for power in first_power:last_power if
            power % powers_step == 0 && scaled_minimum - 1e-9 <= power <= scaled_maximum + 1e-9
        ]
        if length(candidate) < 2
            return candidates
        end
        push!(candidates, candidate)
    end
    @assert false
end

# The value shown for a scaled value of sizes: the real value for a linear or a `Log10Base` scale, and the log value
# for a `Log2Base` scale, the same as the ticks of an axis with the same scale.
function legend_value(scale_configuration::ScaleConfiguration, scaled_value::Real)::Real
    if scale_configuration.log_base === Log10Base
        return exp10(scaled_value)
    else
        return scaled_value
    end
end

function sizes_legend_entry(sizes_mapping::SizesMapping, scaled_value::Real, places::Integer)::SizesLegendEntry
    scale_configuration = sizes_mapping.sizes_configuration.scale
    if scale_configuration.log_base === Log2Base
        value = exp2(scaled_value)
    else
        value = legend_value(scale_configuration, scaled_value)
    end
    return SizesLegendEntry(;
        value,
        pixel_size = pixel_size(sizes_mapping, scaled_value),
        label = scale_value_label(scale_configuration, legend_value(scale_configuration, scaled_value), places),
    )
end

# The SI suffixes for the powers of 1000, as used by Plotly log axes (with `exponentformat = "SI"`).
const SI_SUFFIXES = ("k", "M", "G", "T", "P", "E")

# The SI suffixes for the powers of 1000, as used by Plotly linear axes, up to 10^12. Their default `exponentformat` is
# "B", which writes "B" for 10^9. Beyond 10^14 they write powers of 10 instead.
const LINEAR_SI_SUFFIXES = ("k", "M", "B", "T")

# The label of a `value` shown by an entry of a legend of sizes, or by a tick of a color bar: with `places` decimal
# places, and with SI suffixes for a `Log10Base` scale.
function scale_value_label(scale_configuration::ScaleConfiguration, value::Real, places::Integer)::AbstractString
    if scale_configuration.log_base === Log10Base
        thousands = min(floor(Int, log10(abs(value)) / 3), length(SI_SUFFIXES))
        if thousands > 0
            return decimal_text(value / exp10(3 * thousands), max(0, places - 3 * thousands)) * SI_SUFFIXES[thousands]
        else
            return decimal_text(value, places)
        end
    elseif scale_configuration.log_base === Log2Base
        ticks_prefix = axis_ticks_prefix(scale_configuration)
        @assert ticks_prefix !== nothing
        return ticks_prefix * decimal_text(value, places)
    else
        @assert scale_configuration.log_base === nothing
        return decimal_text(value, places)
    end
end

# The number of decimal places to show a single `value` with, which has no step to take them from: (up to) 3
# significant digits, without trailing zeros.
function single_value_places(value::Real)::Int
    return fewest_places(value, value == 0 ? 0 : max(0, 2 - floor(Int, log10(abs(value)))))
end

# The fewest decimal places, up to `places`, which show a `value` as rounding it to `places` would. These are the
# `places` less the trailing zeros of the rounded value.
function fewest_places(value::Real, places::Integer)::Int
    while places > 0 && round(value; digits = places - 1) == round(value; digits = places)
        places -= 1
    end
    return places
end

# The text of a `value` with exactly this number of decimal `places` (never in scientific notation).
function decimal_text(value::Real, places::Integer)::AbstractString
    digits = string(round(Int, abs(value) * exp10(places)))
    sign = value < 0 && digits != "0" ? "-" : ""
    if places == 0
        return sign * digits
    else
        digits = lpad(digits, places + 1, '0')
        return sign * digits[1:(end - places)] * "." * digits[(end - places + 1):end]
    end
end

# Make an end of the legend of sizes (the 1st entry if `is_first`, the last otherwise) be at a clamped value, with a
# `prefix`. If the nearest entry is too close to it, it is replaced; otherwise, the end is added next to it.
function clamp_sizes_legend_end!(;
    entries::AbstractVector{SizesLegendEntry},
    sizes_mapping::SizesMapping,
    scaled_value::Real,
    places::Integer,
    prefix::AbstractString,
    is_first::Bool,
)::Nothing
    nearest_index = is_first ? 1 : length(entries)
    end_entry = sizes_legend_entry(sizes_mapping, scaled_value, places)
    end_entry = SizesLegendEntry(; end_entry.value, end_entry.pixel_size, label = prefix * end_entry.label)

    if abs(entries[nearest_index].pixel_size - end_entry.pixel_size) < SIZES_LEGEND_MINIMAL_PIXELS_GAP
        entries[nearest_index] = end_entry
    elseif is_first
        pushfirst!(entries, end_entry)
    else
        push!(entries, end_entry)  # UNTESTED
    end

    return nothing
end

"""
    plotly_line_dash(line_style::LineStyle)::Maybe{AbstractString}

Return the Plotly `line_dash` for a `line_style`.
"""
function plotly_line_dash(line_style::LineStyle)::Maybe{AbstractString}
    if line_style == SolidLine
        return nothing
    elseif line_style == DashLine
        return "dash"
    elseif line_style == DotLine
        return "dot"
    elseif line_style == DashDotLine
        return "dashdot"
    else
        @assert false
    end
end

# How many spans of a range the far range extends past each of its ends.
const FAR_RANGE_SPANS = 1000

# How many spans of a range the far range of a trace extends past each of its ends. Plotly moves the points of a trace
# line which are more than 20 plot sizes off the plot, which skews a fill down to them, and the plot shows at least
# the range.
const FAR_TRACE_RANGE_SPANS = 10

# The largest exponent of a far range on a Plotly log axis, whose values are given as 10 to the exponent (computed as a
# `Float32`, like the range).
const FAR_RANGE_LOG10_EXPONENT = 37

# The `range` extended far past both its ends by `spans` spans, so shapes (or traces) reaching them still reach the
# plot's edges when Plotly widens the axis or the user zooms out. On a Plotly log axis it is clamped to the exponents a
# `Float32` can hold, even if the `range` itself reaches past them.
function far_range(
    range::Range,
    scale_configuration::ScaleConfiguration;
    is_plotly_log::Bool,
    spans::Integer = FAR_RANGE_SPANS,
)::Range
    span = range.maximum - range.minimum
    minimum = range.minimum - spans * span
    maximum = range.maximum + spans * span
    if is_plotly_log && scale_configuration.log_base === Log10Base
        minimum = clamp(minimum, -FAR_RANGE_LOG10_EXPONENT, FAR_RANGE_LOG10_EXPONENT)
        maximum = clamp(maximum, -FAR_RANGE_LOG10_EXPONENT, FAR_RANGE_LOG10_EXPONENT)
    end
    return Range(; minimum, maximum)
end

"""
    push_vertical_bands_shapes(
        shapes::AbstractVector{Shape},
        axis_configuration::AxisConfiguration,
        scaled_values_range::Range,
        bands_data::BandsData,
        bands_configuration::BandsConfiguration,
        bands_scale::Real = 1;
        values_ref::AbstractString = "x",
        cross_ref::AbstractString = "y domain",
        is_plotly_log::Bool = false,
    )::Nothing

Push shapes for plotting vertical bands. These shapes need to be places in the layout and not the traces because Plotly.

The offsets of the bands are values of the `values_ref` axis. The bands stretch across the whole of the `cross_ref`
axis. When the graph is split into sub-graphs, push the bands once per sub-graph, using each one's own axis, so they do
not stretch across the gaps between them. The low and high fills reach far past the `scaled_values_range`, so they
reach the plot's edges even if the axis is widened.

If `is_plotly_log`, the coordinates are for a Plotly log axis (see [`plotly_axis_value`](@ref)).
"""
function push_vertical_bands_shapes(
    shapes::AbstractVector{Shape},
    axis_configuration::AxisConfiguration,
    scaled_values_range::Range,
    bands_data::BandsData,
    bands_configuration::BandsConfiguration,
    bands_scale::Real = 1;
    values_ref::AbstractString = "x",
    cross_ref::AbstractString = "y domain",
    is_plotly_log::Bool = false,
)::Nothing
    function plotly_value(scaled_value::Real)::Real
        return plotly_axis_value(axis_configuration.scale, scaled_value; is_plotly_log)
    end

    far_scaled_values_range = far_range(scaled_values_range, axis_configuration.scale; is_plotly_log)

    scaled_low_offset =
        scale_axis_value(axis_configuration.scale, prefer_data(bands_data.low_offset, bands_configuration.low.offset))
    scaled_middle_offset = scale_axis_value(
        axis_configuration.scale,
        prefer_data(bands_data.middle_offset, bands_configuration.middle.offset),
    )
    scaled_high_offset =
        scale_axis_value(axis_configuration.scale, prefer_data(bands_data.high_offset, bands_configuration.high.offset))

    for (band_configuration, scaled_offset) in (
        (bands_configuration.low, scaled_low_offset),
        (bands_configuration.middle, scaled_middle_offset),
        (bands_configuration.high, scaled_high_offset),
    )
        line_style = band_configuration.line.style
        if scaled_offset !== nothing && line_style !== nothing
            push!(
                shapes,
                Core.invokelatest(
                    Shape,
                    "line";
                    line_color = band_configuration.line.color,
                    line_width = band_configuration.line.width,
                    line_dash = plotly_line_dash(line_style),
                    x0 = plotly_value(scaled_offset * bands_scale),
                    x1 = plotly_value(scaled_offset * bands_scale),
                    xref = values_ref,
                    y0 = 0,
                    y1 = 1,
                    yref = cross_ref,
                )::Shape,
            )
        end
    end

    if scaled_low_offset !== nothing && bands_configuration.low.line.is_filled
        push!(
            shapes,
            Core.invokelatest(
                Shape,
                "rect";
                fillcolor = band_fill_color(bands_configuration.low.line.color),
                line_width = 0,
                layer = "below",
                x0 = plotly_value(far_scaled_values_range.minimum),
                x1 = plotly_value(scaled_low_offset * bands_scale),
                xref = values_ref,
                y0 = 0,
                y1 = 1,
                yref = cross_ref,
            )::Shape,
        )
    end

    if scaled_low_offset !== nothing && scaled_high_offset !== nothing && bands_configuration.middle.line.is_filled
        push!(
            shapes,
            Core.invokelatest(
                Shape,
                "rect";
                layer = "below",
                fillcolor = band_fill_color(bands_configuration.middle.line.color),
                line_width = 0,
                x0 = plotly_value(scaled_low_offset * bands_scale),
                x1 = plotly_value(scaled_high_offset * bands_scale),
                xref = values_ref,
                y0 = 0,
                y1 = 1,
                yref = cross_ref,
            )::Shape,
        )
    end

    if scaled_high_offset !== nothing && bands_configuration.high.line.is_filled
        push!(
            shapes,
            Core.invokelatest(
                Shape,
                "rect";
                layer = "below",
                fillcolor = band_fill_color(bands_configuration.high.line.color),
                line_width = 0,
                x0 = plotly_value(scaled_high_offset * bands_scale),
                x1 = plotly_value(far_scaled_values_range.maximum),
                xref = values_ref,
                y0 = 0,
                y1 = 1,
                yref = cross_ref,
            )::Shape,
        )
    end

    return nothing
end

"""
    push_horizontal_bands_shapes(
        shapes::AbstractVector{Shape},
        axis_configuration::AxisConfiguration,
        scaled_values_range::Range,
        bands_data::BandsData,
        bands_configuration::BandsConfiguration,
        bands_scale::Real = 1;
        values_ref::AbstractString = "y",
        cross_ref::AbstractString = "x domain",
        is_plotly_log::Bool = false,
    )::Nothing

Push shapes for plotting horizontal bands. These shapes need to be placed in the layout and not the traces because
Plotly.

The offsets of the bands are values of the `values_ref` axis. The bands stretch across the whole of the `cross_ref`
axis. When the graph is split into sub-graphs, push the bands once per sub-graph, using each one's own axis, so they do
not stretch across the gaps between them. The low and high fills reach far past the `scaled_values_range`, so they
reach the plot's edges even if the axis is widened.

If `is_plotly_log`, the coordinates are for a Plotly log axis (see [`plotly_axis_value`](@ref)).
"""
function push_horizontal_bands_shapes(
    shapes::AbstractVector{Shape},
    axis_configuration::AxisConfiguration,
    scaled_values_range::Range,
    bands_data::BandsData,
    bands_configuration::BandsConfiguration,
    bands_scale::Real = 1;
    values_ref::AbstractString = "y",
    cross_ref::AbstractString = "x domain",
    is_plotly_log::Bool = false,
)::Nothing
    function plotly_value(scaled_value::Real)::Real
        return plotly_axis_value(axis_configuration.scale, scaled_value; is_plotly_log)
    end

    far_scaled_values_range = far_range(scaled_values_range, axis_configuration.scale; is_plotly_log)

    scaled_low_offset =
        scale_axis_value(axis_configuration.scale, prefer_data(bands_data.low_offset, bands_configuration.low.offset))
    scaled_middle_offset = scale_axis_value(
        axis_configuration.scale,
        prefer_data(bands_data.middle_offset, bands_configuration.middle.offset),
    )
    scaled_high_offset =
        scale_axis_value(axis_configuration.scale, prefer_data(bands_data.high_offset, bands_configuration.high.offset))

    for (band_configuration, scaled_offset) in (
        (bands_configuration.low, scaled_low_offset),
        (bands_configuration.middle, scaled_middle_offset),
        (bands_configuration.high, scaled_high_offset),
    )
        line_style = band_configuration.line.style
        if scaled_offset !== nothing && line_style !== nothing
            push!(
                shapes,
                Core.invokelatest(
                    Shape,
                    "line";
                    line_color = band_configuration.line.color,
                    line_width = band_configuration.line.width,
                    line_dash = plotly_line_dash(line_style),
                    y0 = plotly_value(scaled_offset * bands_scale),
                    y1 = plotly_value(scaled_offset * bands_scale),
                    yref = values_ref,
                    x0 = 0,
                    x1 = 1,
                    xref = cross_ref,
                )::Shape,
            )
        end
    end

    if scaled_low_offset !== nothing && bands_configuration.low.line.is_filled
        push!(
            shapes,
            Core.invokelatest(
                Shape,
                "rect";
                fillcolor = band_fill_color(bands_configuration.low.line.color),
                line_width = 0,
                layer = "below",
                y0 = plotly_value(far_scaled_values_range.minimum),
                y1 = plotly_value(scaled_low_offset * bands_scale),
                yref = values_ref,
                x0 = 0,
                x1 = 1,
                xref = cross_ref,
            )::Shape,
        )
    end

    if scaled_low_offset !== nothing && scaled_high_offset !== nothing && bands_configuration.middle.line.is_filled
        push!(
            shapes,
            Core.invokelatest(
                Shape,
                "rect";
                layer = "below",
                fillcolor = band_fill_color(bands_configuration.middle.line.color),
                line_width = 0,
                y0 = plotly_value(scaled_low_offset * bands_scale),
                y1 = plotly_value(scaled_high_offset * bands_scale),
                yref = values_ref,
                x0 = 0,
                x1 = 1,
                xref = cross_ref,
            )::Shape,
        )
    end

    if scaled_high_offset !== nothing && bands_configuration.high.line.is_filled
        push!(
            shapes,
            Core.invokelatest(
                Shape,
                "rect";
                layer = "below",
                fillcolor = band_fill_color(bands_configuration.high.line.color),
                line_width = 0,
                y0 = plotly_value(scaled_high_offset * bands_scale),
                y1 = plotly_value(far_scaled_values_range.maximum),
                yref = values_ref,
                x0 = 0,
                x1 = 1,
                xref = cross_ref,
            )::Shape,
        )
    end

    return nothing
end

@enum Side Left BottomLeft Bottom BottomRight Right TopRight Top TopLeft

struct BandPoint
    point::ScaledPoint
    side::Side
end

"""
    push_diagonal_bands_shapes(
        shapes::AbstractVector{Shape},
        axis_configuration::AxisConfiguration,
        x_scaled_values_range::Range,
        y_scaled_values_range::Range,
        bands_data::BandsData,
        bands_configuration::BandsConfiguration;
        is_plotly_log::Bool = false,
    )::Nothing

Push shapes for plotting diagonal bands. These shapes need to be placed in the layout and not the traces because Plotly.
The lines and fills reach far past the `x_scaled_values_range` and `y_scaled_values_range`, so they reach the plot's
edges even if the axes are widened.

If `is_plotly_log`, the coordinates are for Plotly log axes (see [`plotly_axis_value`](@ref)).
"""
function push_diagonal_bands_shapes(
    shapes::AbstractVector{Shape},
    axis_configuration::AxisConfiguration,
    x_scaled_values_range::Range,
    y_scaled_values_range::Range,
    bands_data::BandsData,
    bands_configuration::BandsConfiguration;
    is_plotly_log::Bool = false,
)::Nothing
    far_x_scaled_values_range = far_range(x_scaled_values_range, axis_configuration.scale; is_plotly_log)
    far_y_scaled_values_range = far_range(y_scaled_values_range, axis_configuration.scale; is_plotly_log)

    low_band_points = push_diagonal_bands_line(
        shapes,
        axis_configuration,
        is_plotly_log,
        far_x_scaled_values_range,
        far_y_scaled_values_range,
        bands_data.low_offset,
        bands_configuration.low,
    )
    push_diagonal_bands_line(
        shapes,
        axis_configuration,
        is_plotly_log,
        far_x_scaled_values_range,
        far_y_scaled_values_range,
        bands_data.middle_offset,
        bands_configuration.middle,
    )
    high_band_points = push_diagonal_bands_line(
        shapes,
        axis_configuration,
        is_plotly_log,
        far_x_scaled_values_range,
        far_y_scaled_values_range,
        bands_data.high_offset,
        bands_configuration.high,
    )

    if low_band_points !== nothing && bands_configuration.low.line.is_filled
        push_diagonal_bands_low_fill(
            shapes,
            axis_configuration,
            is_plotly_log,
            far_x_scaled_values_range,
            far_y_scaled_values_range,
            low_band_points,
            bands_configuration.low,
        )
    end

    if low_band_points !== nothing && high_band_points !== nothing && bands_configuration.middle.line.is_filled
        push_diagonal_bands_middle_fill(
            shapes,
            axis_configuration,
            is_plotly_log,
            far_x_scaled_values_range,
            far_y_scaled_values_range,
            low_band_points,
            high_band_points,
            bands_configuration.middle,
        )
    end

    if high_band_points !== nothing && bands_configuration.high.line.is_filled
        push_diagonal_bands_high_fill(
            shapes,
            axis_configuration,
            is_plotly_log,
            far_x_scaled_values_range,
            far_y_scaled_values_range,
            high_band_points,
            bands_configuration.high,
        )
    end

    return nothing
end

function push_diagonal_bands_line(
    shapes::AbstractVector{Shape},
    axis_configuration::AxisConfiguration,
    is_plotly_log::Bool,
    x_scaled_values_range::Range,
    y_scaled_values_range::Range,
    data_offset::Maybe{Real},
    band_configuration::BandConfiguration,
)::Maybe{Tuple{BandPoint, BandPoint}}
    offset = prefer_data(data_offset, band_configuration.offset)
    start_point = start_diagonal_band_point(axis_configuration, x_scaled_values_range, y_scaled_values_range, offset)
    end_point = end_diagonal_band_point(axis_configuration, x_scaled_values_range, y_scaled_values_range, offset)
    @assert (start_point === nothing) == (end_point === nothing)
    if start_point === nothing || end_point === nothing
        return nothing
    end

    line_style = band_configuration.line.style
    if line_style !== nothing
        push!(
            shapes,
            Core.invokelatest(
                Shape,
                "line";
                line_color = band_configuration.line.color,
                line_width = band_configuration.line.width,
                line_dash = plotly_line_dash(line_style),
                y0 = plotly_axis_value(axis_configuration.scale, start_point.point.y; is_plotly_log),
                y1 = plotly_axis_value(axis_configuration.scale, end_point.point.y; is_plotly_log),
                yref = "y",
                x0 = plotly_axis_value(axis_configuration.scale, start_point.point.x; is_plotly_log),
                x1 = plotly_axis_value(axis_configuration.scale, end_point.point.x; is_plotly_log),
                xref = "x",
            )::Shape,
        )
    end

    return (start_point, end_point)
end

function start_diagonal_band_point(::AxisConfiguration, ::Range, ::Range, ::Nothing)::Nothing
    return nothing
end

function start_diagonal_band_point(
    axis_configuration::AxisConfiguration,
    x_scaled_values_range::Range,
    y_scaled_values_range::Range,
    offset::Real,
)::Maybe{BandPoint}
    scaled_offset = scale_axis_offset(axis_configuration.scale, offset)
    bottom = ScaledPoint(; x = y_scaled_values_range.minimum - scaled_offset, y = y_scaled_values_range.minimum)
    left = ScaledPoint(; x = x_scaled_values_range.minimum, y = x_scaled_values_range.minimum + scaled_offset)

    if is_in_bounds(x_scaled_values_range, y_scaled_values_range, bottom)
        if is_in_bounds(x_scaled_values_range, y_scaled_values_range, left)
            @assert isapprox(bottom.x, left.x)
            @assert isapprox(bottom.y, left.y)
            return BandPoint(bottom, BottomLeft)
        else
            return BandPoint(bottom, Bottom)
        end
    elseif is_in_bounds(x_scaled_values_range, y_scaled_values_range, left)
        return BandPoint(left, Left)
    else
        return nothing  # UNTESTED
    end
end

function end_diagonal_band_point(::AxisConfiguration, ::Range, ::Range, ::Nothing)::Nothing
    return nothing
end

function end_diagonal_band_point(
    axis_configuration::AxisConfiguration,
    x_scaled_values_range::Range,
    y_scaled_values_range::Range,
    offset::Real,
)::Maybe{BandPoint}
    scaled_offset = scale_axis_offset(axis_configuration.scale, offset)
    top = ScaledPoint(; x = y_scaled_values_range.maximum - scaled_offset, y = y_scaled_values_range.maximum)
    right = ScaledPoint(; x = x_scaled_values_range.maximum, y = x_scaled_values_range.maximum + scaled_offset)

    if is_in_bounds(x_scaled_values_range, y_scaled_values_range, top)
        if is_in_bounds(x_scaled_values_range, y_scaled_values_range, right)
            @assert isapprox(top.x, right.x)
            @assert isapprox(top.y, right.y)
            return BandPoint(top, TopRight)
        else
            return BandPoint(top, Top)
        end
    elseif is_in_bounds(x_scaled_values_range, y_scaled_values_range, right)
        return BandPoint(right, Right)
    else
        return nothing  # UNTESTED
    end
end

# The distance between a diagonal band and the X = Y line, in plotted values, for a band at the `offset` (in the data's
# units). On a log axis the plotted values are `log((value + regularization) * scale)`, so a multiplicative offset is
# `log(offset)` whatever the percent's scale. On a linear axis they are `value * scale + regularization`, so an
# additive offset is scaled too.
function scale_axis_offset(scale_configuration::ScaleConfiguration, offset::Real)::Real
    if scale_configuration.log_base === Log10Base
        return log10(offset)
    elseif scale_configuration.log_base === Log2Base
        return log2(offset)
    else
        @assert scale_configuration.log_base === nothing
        if scale_configuration.percent
            return offset * 100
        else
            return offset
        end
    end
end

function is_in_bounds(x_scaled_values_range::Range, y_scaled_values_range::Range, point::ScaledPoint)::Bool
    return (x_scaled_values_range.minimum <= point.x <= x_scaled_values_range.maximum) &&
           (y_scaled_values_range.minimum <= point.y <= y_scaled_values_range.maximum)
end

function push_diagonal_bands_low_fill(
    shapes::AbstractVector{Shape},
    axis_configuration::AxisConfiguration,
    is_plotly_log::Bool,
    x_scaled_values_range::Range,
    y_scaled_values_range::Range,
    band_points::Tuple{BandPoint, BandPoint},
    band_configuration::BandConfiguration,
)::Nothing
    path_parts = PathParts(; scale_configuration = axis_configuration.scale, is_plotly_log)

    to_bottom_right(path_parts, x_scaled_values_range, y_scaled_values_range)
    if band_points[1].side == Left
        to_bottom_left(path_parts, x_scaled_values_range, y_scaled_values_range)
    end
    to_start_point(path_parts, band_points)
    to_end_point(path_parts, band_points)
    if band_points[2].side == Top
        to_top_right(path_parts, x_scaled_values_range, y_scaled_values_range)
    end

    push_fill_path(shapes, path_parts, band_configuration)
    return nothing
end

function push_diagonal_bands_high_fill(
    shapes::AbstractVector{Shape},
    axis_configuration::AxisConfiguration,
    is_plotly_log::Bool,
    x_scaled_values_range::Range,
    y_scaled_values_range::Range,
    band_points::Tuple{BandPoint, BandPoint},
    band_configuration::BandConfiguration,
)::Nothing
    path_parts = PathParts(; scale_configuration = axis_configuration.scale, is_plotly_log)

    to_top_left(path_parts, x_scaled_values_range, y_scaled_values_range)
    if band_points[1].side == Bottom
        to_bottom_left(path_parts, x_scaled_values_range, y_scaled_values_range)
    end
    to_start_point(path_parts, band_points)
    to_end_point(path_parts, band_points)
    if band_points[2].side == Right
        to_top_right(path_parts, x_scaled_values_range, y_scaled_values_range)
    end

    push_fill_path(shapes, path_parts, band_configuration)
    return nothing
end

function push_diagonal_bands_middle_fill(
    shapes::AbstractVector{Shape},
    axis_configuration::AxisConfiguration,
    is_plotly_log::Bool,
    x_scaled_values_range::Range,
    y_scaled_values_range::Range,
    low_band_points::Tuple{BandPoint, BandPoint},
    high_band_points::Tuple{BandPoint, BandPoint},
    band_configuration::BandConfiguration,
)::Nothing
    path_parts = PathParts(; scale_configuration = axis_configuration.scale, is_plotly_log)

    to_start_point(path_parts, high_band_points)
    to_end_point(path_parts, high_band_points)
    if high_band_points[2].side == Top && low_band_points[2].side == Right
        to_top_right(path_parts, x_scaled_values_range, y_scaled_values_range)
    end
    to_end_point(path_parts, low_band_points)
    to_start_point(path_parts, low_band_points)
    if high_band_points[1].side == Left && low_band_points[1].side == Bottom
        to_bottom_left(path_parts, x_scaled_values_range, y_scaled_values_range)
    end

    push_fill_path(shapes, path_parts, band_configuration)
    return nothing
end

# The parts of a Plotly SVG path, given scaled points and emitting them as Plotly coordinates.
@kwdef struct PathParts
    scale_configuration::ScaleConfiguration
    is_plotly_log::Bool
    parts::Vector{String} = String[]
end

function to_point(path_parts::PathParts, x::Real, y::Real)::Nothing
    push!(path_parts.parts, isempty(path_parts.parts) ? "M" : "L")
    for value in (x, y)
        plotly_value = plotly_axis_value(path_parts.scale_configuration, value; path_parts.is_plotly_log)
        push!(path_parts.parts, string(plotly_value))
    end
    return nothing
end

function to_start_point(path_parts::PathParts, band_points::Tuple{BandPoint, BandPoint})::Nothing
    to_point(path_parts, band_points[1].point.x, band_points[1].point.y)
    return nothing
end

function to_end_point(path_parts::PathParts, band_points::Tuple{BandPoint, BandPoint})::Nothing
    to_point(path_parts, band_points[2].point.x, band_points[2].point.y)
    return nothing
end

function to_bottom_left(path_parts::PathParts, x_scaled_values_range::Range, y_scaled_values_range::Range)::Nothing
    to_point(path_parts, x_scaled_values_range.minimum, y_scaled_values_range.minimum)
    return nothing
end

function to_bottom_right(path_parts::PathParts, x_scaled_values_range::Range, y_scaled_values_range::Range)::Nothing
    to_point(path_parts, x_scaled_values_range.maximum, y_scaled_values_range.minimum)
    return nothing
end

function to_top_left(path_parts::PathParts, x_scaled_values_range::Range, y_scaled_values_range::Range)::Nothing
    to_point(path_parts, x_scaled_values_range.minimum, y_scaled_values_range.maximum)
    return nothing
end

function to_top_right(path_parts::PathParts, x_scaled_values_range::Range, y_scaled_values_range::Range)::Nothing
    to_point(path_parts, x_scaled_values_range.maximum, y_scaled_values_range.maximum)
    return nothing
end

function push_fill_path(
    shapes::AbstractVector{Shape},
    path_parts::PathParts,
    band_configuration::BandConfiguration,
)::Nothing
    push!(path_parts.parts, "Z")

    push!(
        shapes,
        Core.invokelatest(
            Shape,
            "path";
            layer = "below",
            fillcolor = band_fill_color(band_configuration.line.color),
            path = join(path_parts.parts, " "),
            line_width = 0,
            yref = "y",
            xref = "x",
        )::Shape,
    )

    return nothing
end

"""
    fill_color(line_color::Maybe{AbstractString})::Maybe{AbstractString}

Return a fill color based on a `line_color`. The fill color is twice as transparent as the line color.
"""
function fill_color(::Nothing)::Nothing
    return nothing
end

function fill_color(line_color::AbstractString)::AbstractString
    rgba = parse(RGBA, line_color)
    return "#$(hex(RGBA(rgba.r, rgba.g, rgba.b, rgba.alpha * 0.5), :RRGGBBAA))"
end

# The fill of a band whose line has the `line_color`. Plotly draws a shape's line black by default.
function band_fill_color(line_color::Maybe{AbstractString})::AbstractString
    return fill_color(something(line_color, "black"))
end

"""
    plotly_title(title::Maybe{AbstractString})::Maybe{AbstractDict}

Return the Plotly form of a `title` (of the figure, an axis, a color bar, ...), or `nothing` if there is none. Plotly
ignores a title given as a plain string, so it is given as the `text` of the title.
"""
function plotly_title(::Nothing)::Nothing
    return nothing
end

function plotly_title(title::AbstractString)::AbstractDict
    return Dict{Symbol, Any}(:text => title)
end

"""
    prefer_data(data_value::Any, configuration_value::Any)::Any
    prefer_data(data_values::Maybe{AbstractVector}, index::Integer, configuration_value::Any)::Any

Return a value to use, prefering the data value (which may be in a vector, where a `nothing` vector or entry also falls
back to the configuration value) to the configuration value.
"""
function prefer_data(data_value::Any, configuration_value::Any)::Any
    if data_value === nothing
        return configuration_value
    else
        return data_value
    end
end

function prefer_data(data_values::Maybe{AbstractVector}, index::Integer, configuration_value::Any)::Any
    if data_values === nothing || data_values[index] === nothing
        return configuration_value
    else
        return data_values[index]
    end
end

"""
    displayed_annotations(
        annotations::AbstractVector{AnnotationData},
        order::Maybe{AbstractVector{<:Integer}},
    )::AbstractVector{AnnotationData}

The annotations which are actually drawn, in the order they are drawn in: reordered by the `order`, leaving out the
ones that are not `is_shown`. A hidden annotation gives up its place, so the rest of the row closes up.
"""
function displayed_annotations(
    annotations::AbstractVector{AnnotationData},
    order::Maybe{AbstractVector{<:Integer}},
)::AbstractVector{AnnotationData}
    return AnnotationData[
        annotations[index] for index in prefer_data(order, 1:length(annotations)) if annotations[index].is_shown
    ]
end

# The indices of the `parts` which are `is_shown`, in the order of the `ordered_indices`.
function shown_indices(ordered_indices::AbstractVector{T}, parts::AbstractVector)::Vector{T} where {T <: Integer}
    return T[index for index in ordered_indices if parts[index].is_shown]
end

"""
    collect_range!(
        range::MaybeRange,
        values::Maybe{Union{Tuple{Vararg{Maybe{Real}}}, AbstractVector{<:Maybe{Real}}}},
    )::Nothing

Expand the `range` to cover the `values` (ignoring `nothing` values).
"""
function collect_range!(
    range::MaybeRange,
    values::Maybe{Union{Tuple{Vararg{Maybe{Real}}}, AbstractVector{<:Maybe{Real}}}},
)::Nothing
    if values !== nothing
        for value in values
            # Validation rejects non-finite data, so reaching here means some validation was skipped or is incomplete.
            @assert value === nothing || isfinite(value) "non-finite value in a computed range: $(value)"
            # The bounds are rounded outward to `Float32`, so the range covers the values (see `Range`).
            if value !== nothing && (range.minimum === nothing || value < range.minimum)
                range.minimum = Float32(value, RoundDown)
            end
            if value !== nothing && (range.maximum === nothing || value > range.maximum)
                range.maximum = Float32(value, RoundUp)
            end
        end
    end

    return nothing
end

"""
    range_values(
        scale_configuration::ScaleConfiguration,
        values::AbstractArray,
        mask::Maybe{AbstractArray{Bool}},
    )::AbstractArray

The `values` which take part in the implicit range: all of them, unless the scale does not `include_hidden`, in which
case only the ones shown by the `mask`.
"""
function range_values(
    scale_configuration::ScaleConfiguration,
    values::AbstractArray,
    mask::Maybe{AbstractArray{Bool}},
)::AbstractArray
    if mask === nothing || scale_configuration.include_hidden
        return values
    else
        return values[mask]
    end
end

"""
    collect_hidden_range!(
        range::MaybeRange,
        scale_configuration::ScaleConfiguration,
        scaled_values::AbstractVector{<:Real},
        mask::Maybe{Union{AbstractVector{Bool}, BitVector}},
    )::Nothing

Expand the implicit `range` to cover the hidden `scaled_values` (the ones whose `mask` is false), if the scale does
`include_hidden`. The shown values are collected by whoever draws them.
"""
function collect_hidden_range!(
    range::MaybeRange,
    scale_configuration::ScaleConfiguration,
    scaled_values::AbstractVector{<:Real},
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}},
)::Nothing
    if mask !== nothing && scale_configuration.include_hidden
        collect_range!(range, scaled_values[map(!, mask)])
    end
    return nothing
end

"""
    @kwdef struct SubGraph
        index::Int
        n_graphs::Int
        graphs_gap::Maybe{Float32}
        mirrored::Bool = false
        n_annotations::Int = 0
        annotation_size::Maybe{AnnotationSize} = nothing
        is_vertical::Bool = false
        extra_data_gap::Int = 0
        dendogram_size::Maybe{Float32} = nothing
        pixel_length::Maybe{Float32} = nothing
    end

Identify one sub-graph out of a set of `n_graphs` adjacent graphs along some axis. If the `index` is 1, this is the 1st
sub-graph (used top initialize some values such as the legend group title). If `graphs_gap` is `nothing` then the
sub-graphs are plotted on top of each other, which affects axis parameters; otherwise, the sub-graphs are plotted with
this gap, which affects layout parameters.

If `mirrored`, the sub-graphs are paired - an odd one and the even one following it - and the `graphs_gap` is only
placed between the pairs; the two sub-graphs of a pair are adjacent, meeting at the axis they share. The `n_graphs`
must then be even.

This also supports `n_annotations` (of the other axis) with `annotation_size` (along this axis). If the index is
negative, it is the (negated) index of an annotation (of the other axis). The annotations are in reading order: left to
right along a horizontal axis, and top to bottom if `is_vertical`. The `extra_data_gap` widens the gap between
the annotations and the data beyond the annotations' own gap (e.g. so a tick label of the data's axis doesn't reach the
annotations).

If the `index` is 0, this is the dendogram graph (of the other axis) with `dendogram_size` (along this axis).

The `graphs_gap`, `annotation_size`, `extra_data_gap` and `dendogram_size` are in pixels. The `pixel_length` is the
length of the plot's area along this axis, in pixels, which turns them into fractions of the axis. It must be given to
compute the sub-graph's domain.
"""
@kwdef struct SubGraph
    index::Int
    n_graphs::Int
    graphs_gap::Maybe{Float32}
    mirrored::Bool = false
    n_annotations::Int = 0
    annotation_size::Maybe{AnnotationSize} = nothing
    is_vertical::Bool = false
    extra_data_gap::Int = 0
    dendogram_size::Maybe{Float32} = nothing
    pixel_length::Maybe{Float32} = nothing
end

# The number of gaps between the sub-graphs. Mirrored, the gap is only between the pairs, so there is one less gap than
# there are pairs; otherwise there is one between each two sub-graphs.
function n_sub_graph_gaps(n_graphs::Integer, mirrored::Bool)::Int
    if mirrored
        @assert n_graphs % 2 == 0
        return div(n_graphs, 2) - 1
    else
        return n_graphs - 1
    end
end

# The size of each annotation, the gap following it, the gap between the sub-graphs, and the size of the dendogram (0
# if none), as fractions of the axis.
function sub_graph_overhead_sizes(sub_graph::SubGraph)::NTuple{4, Float64}
    pixel_length = sub_graph.pixel_length
    @assert pixel_length !== nothing
    if sub_graph.annotation_size === nothing
        annotation_size = annotation_gap = 0.0
    else
        annotation_size = sub_graph.annotation_size.size / pixel_length
        annotation_gap = sub_graph.annotation_size.gap / pixel_length
    end
    graphs_gap = prefer_data(sub_graph.graphs_gap, 0) / pixel_length
    dendogram_size = prefer_data(sub_graph.dendogram_size, 0) / pixel_length
    return (annotation_size, annotation_gap, graphs_gap, dendogram_size)
end

# The pixels which a set of sub-graphs along one axis spends beside its data area, on annotations and a dendogram, each
# with what it is, for `data_overheads`.
function sub_graphs_overheads(;
    n_annotations::Integer = 0,
    annotation_size::Maybe{AnnotationSize} = nothing,
    extra_data_gap::Integer = 0,
    dendogram_size::Integer = 0,
)::Vector{Pair{String, Int}}
    overheads = Pair{String, Int}[]
    if n_annotations > 0
        @assert annotation_size !== nothing
        push!(
            overheads,
            "$(n_annotations) annotations of $(annotation_size.size) + $(annotation_size.gap)" =>
                n_annotations * (annotation_size.size + annotation_size.gap),
        )
        if extra_data_gap > 0
            push!(overheads, "gap of the annotations from the first tick label" => extra_data_gap)
        end
    end
    if dendogram_size > 0
        push!(overheads, "dendogram" => dendogram_size)
    end
    return overheads
end

# The pixels of the gaps between a set of sub-graphs along one axis, within the data area, for `data_gaps`.
function sub_graphs_gaps(;
    n_graphs::Integer,
    graphs_gap::Maybe{Integer},
    mirrored::Bool = false,
)::Vector{Pair{String, Int}}
    n_gaps = n_sub_graph_gaps(n_graphs, mirrored)
    if graphs_gap === nothing || graphs_gap == 0 || n_gaps == 0
        return Pair{String, Int}[]
    end
    return ["$(n_gaps) gaps between graphs of $(graphs_gap)" => n_gaps * graphs_gap]
end

# The position (from 1 at the start of the axis) of the annotation at the `annotation_index` out of the
# `n_annotations`. The annotations are in reading order. A Plotly axis grows upward, so a vertical axis stacks them from
# its far end.
function annotation_stack_position(; annotation_index::Integer, n_annotations::Integer, is_vertical::Bool)::Int
    if is_vertical
        return n_annotations - annotation_index + 1
    else
        return annotation_index
    end
end

# The anchor of a names axis drawn across a stack of `n_annotations` annotations, whose axes have the `axis_letter`.
# The names belong outside everything, so this is the axis of the annotation at the start of the axis (see
# `annotation_stack_position`). This is `nothing` when that annotation is the 1st one, since Plotly anchors an axis
# to the 1st axis of the other direction by default.
function annotations_names_anchor(;
    axis_letter::AbstractString,
    n_annotations::Integer,
    is_vertical::Bool,
)::Maybe{AbstractString}
    if is_vertical && n_annotations > 1
        return plotly_axis(axis_letter, n_annotations; short = true)
    else
        return nothing
    end
end

"""
    plotly_sub_graph_domain(sub_graph::SubGraph)::Maybe{AbstractVector{<:AbstractFloat}}

Return the plotly domain (region of the overall figure) for a specific `sub_graph`.
"""
function plotly_sub_graph_domain(sub_graph::SubGraph)::Maybe{AbstractVector{<:AbstractFloat}}
    axis_index = sub_graph.index

    n_graphs = sub_graph.n_graphs
    if sub_graph.graphs_gap === nothing
        n_graphs = 1
        if axis_index > 0
            axis_index = 1
        end
    end

    if n_graphs == 1 && sub_graph.n_annotations == 0 && prefer_data(sub_graph.dendogram_size, 0) == 0
        return nothing
    end

    annotation_size, annotation_gap, graphs_gap, dendogram_size = sub_graph_overhead_sizes(sub_graph)

    annotations_size = (annotation_gap + annotation_size) * sub_graph.n_annotations

    # A mirrored pair of sub-graphs meets in the middle, so when they are the only two, the annotations belong in that
    # middle - the spine of the butterfly - rather than outside the whole of it. More than one pair has more than one
    # such middle and no single spine, so there the annotations stay where they are for any other graph.
    is_spine = sub_graph.mirrored && n_graphs == 2 && sub_graph.n_annotations > 0

    if axis_index > 0
        @assert 1 <= axis_index <= n_graphs

        if sub_graph.n_annotations == 0 || is_spine
            start_graph_offset = 0.0
        else
            @assert sub_graph.annotation_size !== nothing
            @assert sub_graph.pixel_length !== nothing
            start_graph_offset = annotations_size + sub_graph.extra_data_gap / sub_graph.pixel_length
        end

        graphs_total_size = 1 - start_graph_offset - n_sub_graph_gaps(n_graphs, sub_graph.mirrored) * graphs_gap
        if is_spine
            graphs_total_size -= annotations_size
        end
        graphs_total_size -= dendogram_size
        graph_size = graphs_total_size / n_graphs

        # Mirrored, only the pairs before this sub-graph contribute a gap; otherwise every sub-graph before it does.
        if sub_graph.mirrored
            n_gaps_before = div(axis_index - 1, 2)
        else
            n_gaps_before = axis_index - 1
        end
        start_graph_offset += (axis_index - 1) * graph_size + n_gaps_before * graphs_gap
        if is_spine && axis_index == 2
            start_graph_offset += annotations_size
        end
        end_graph_offset = start_graph_offset + graph_size

    elseif axis_index < 0
        axis_index = -axis_index
        @assert 1 <= axis_index <= sub_graph.n_annotations
        @assert sub_graph.annotation_size !== nothing
        if is_spine
            # Half a gap on each side of the band of annotations, so that it sits evenly between the two sides.
            start_graph_offset = (1 - annotations_size) / 2 + annotation_gap / 2
        else
            start_graph_offset = 0.0
        end
        stack_position =
            annotation_stack_position(; annotation_index = axis_index, sub_graph.n_annotations, sub_graph.is_vertical)
        start_graph_offset += (stack_position - 1) * (annotation_gap + annotation_size)
        end_graph_offset = start_graph_offset + annotation_size

    else
        @assert prefer_data(sub_graph.dendogram_size, 0) > 0
        start_graph_offset = 1 - dendogram_size
        end_graph_offset = 1
    end

    # Accumulating the offsets of many sub-graphs can drift past the edges of the figure by an epsilon.
    start_graph_offset = max(start_graph_offset, 0)
    end_graph_offset = min(end_graph_offset, 1)

    @assert 0 <= start_graph_offset < end_graph_offset <= 1
    return [start_graph_offset, end_graph_offset]
end

# Add to the `pixel_patches` (unless they are `nothing`) how `SOME_GRAPHS_SCRIPT` keeps the domain of the `axis` exact
# when the plot is drawn at another size: the domain of the `sub_graph`, placed along its `pixel_length`. It is affine
# in the scalar `1 / L` (named `"width"` or `"height"`, by the `axis`), where `L` is the plot's length along the axis. A
# sub-graph without a domain has nothing to patch.
function add_sub_graph_domain_pixel_patch!(
    pixel_patches::Maybe{PixelPatches};
    axis::AbstractString,
    sub_graph::SubGraph,
)::Nothing
    if pixel_patches === nothing
        return nothing
    end
    pixel_length = sub_graph.pixel_length
    @assert pixel_length !== nothing
    domain_of(inverse_pixel_length::Real)::Maybe{AbstractVector{<:AbstractFloat}} =
        plotly_sub_graph_domain(with_field(sub_graph, :pixel_length, 1 / inverse_pixel_length))
    if domain_of(1 / pixel_length) === nothing
        return nothing
    end
    axis_letter = axis[1:1]
    scalar = axis_letter == "x" ? "width" : "height"
    add_pixel_scalar!(pixel_patches, scalar; axis = axis_letter)
    base, rate = affine_coefficients(domain_of, 1 / pixel_length, 1 / (2 * pixel_length))  # NOJET
    add_pixel_patch!(pixel_patches; path = "$(axis).domain", scalar, base, rate)
    return nothing
end

"""
    plotly_sub_graph_axes(;
        basis_sub_graph::Maybe{SubGraph} = nothing,
        values_sub_graph::Maybe{SubGraph} = nothing,
        values_orientation::ValuesOrientation,
    )::Tuple{
        Maybe{Integer},
        Maybe{AbstractFloat},
        Maybe{Integer},
        Maybe{AbstractFloat},
    }

Return the X axis index and zero value, and the Y axis index and zero value, for a sub-graph.
"""
function plotly_sub_graph_axes(;
    basis_sub_graph::Maybe{SubGraph} = nothing,
    values_sub_graph::Maybe{SubGraph} = nothing,
    values_orientation::ValuesOrientation,
)::Tuple{Maybe{Integer}, Maybe{AbstractFloat}, Maybe{Integer}, Maybe{AbstractFloat}}
    basis_axis_index, basis_zero_value = plotly_sub_graph_axis(basis_sub_graph)
    values_axis_index, values_zero_value = plotly_sub_graph_axis(values_sub_graph)

    if values_orientation == VerticalValues
        return (basis_axis_index, basis_zero_value, values_axis_index, values_zero_value)
    elseif values_orientation == HorizontalValues
        return (values_axis_index, values_zero_value, basis_axis_index, basis_zero_value)
    else
        @assert false
    end
end

function plotly_sub_graph_axis(::Nothing)::Tuple{Nothing, Nothing}
    return (nothing, nothing)
end

function plotly_sub_graph_axis(sub_graph::SubGraph)::Tuple{Maybe{Integer}, Maybe{AbstractFloat}}
    axis_index = sub_graph.index
    n_graphs = sub_graph.n_graphs

    if sub_graph.graphs_gap === nothing
        n_graphs = 1
        if axis_index > 0
            axis_index = 1
        end
    end

    if axis_index < 0
        axis_index = -axis_index
        @assert axis_index <= sub_graph.n_annotations
    elseif axis_index == 0
        axis_index = sub_graph.n_annotations + sub_graph.n_graphs + 1
    else
        @assert axis_index <= sub_graph.n_graphs
        axis_index = sub_graph.n_annotations + axis_index
    end

    zero_value = sub_graph.index > 0 && n_graphs > 1 ? 0 : nothing

    return (axis_index, zero_value)
end

"""
    @kwdef mutable struct ConfiguredColors
        colors_title::Maybe{String}
        colors_configuration::ColorsConfiguration
        colors_scale_index::Maybe{Int}
        original_color_values::Maybe{
            Union{AbstractVector{<:AbstractString}, AbstractVector{<:Real}, AbstractMatrix{<:Real}},
        }
        final_colors_values::Maybe{
            Union{AbstractVector{<:AbstractString}, AbstractVector{<:Real}, AbstractMatrix{<:Real}},
        }
        final_colors_range::Maybe{Range}
        final_categorical_palette::Maybe{CategoricalColors} = nothing
        scaled_colors_palette::Maybe{AbstractVector{<:Tuple{Real, AbstractString}}}
        show_in_legend::Bool
        legend_labels::Vector{String} = String[]
        show_scale::Bool
    end

Colors data after applying the configuration. The `final_categorical_palette` is the categorical palette of categorical
colors, either as configured or (for [`AutomaticColors`](@ref SomeGraphs.SomeGraphsSchema.AutomaticColors)) as picked
automatically. The `legend_labels` are the entries of the categorical legend of an annotation (see
`push_annotation_traces!`).
"""
@kwdef mutable struct ConfiguredColors
    colors_title::Maybe{String}
    colors_configuration::ColorsConfiguration
    colors_scale_index::Maybe{Int}
    original_color_values::Maybe{
        Union{AbstractVector{<:AbstractString}, AbstractVector{<:Real}, AbstractMatrix{<:Real}},
    }
    final_colors_values::Maybe{Union{AbstractVector{<:AbstractString}, AbstractVector{<:Real}, AbstractMatrix{<:Real}}}
    final_colors_range::Maybe{Range}
    final_categorical_palette::Maybe{CategoricalColors} = nothing
    scaled_colors_palette::Maybe{AbstractVector{<:Tuple{Real, AbstractString}}}
    show_in_legend::Bool
    legend_labels::Vector{String} = String[]
    show_scale::Bool
end

# The color of an entity with no categorical color. Plotly rejects an empty color, so this is a fully transparent one.
const NO_COLOR = "rgba(0,0,0,0)"

"""
    configured_colors(;
        colors_configuration::ColorsConfiguration,
        colors_title::Maybe{AbstractString},
        colors_values::Maybe{Union{AbstractVector{<:Real}, AbstractVector{<:AbstractString}, AbstractMatrix{<:Real}}},
        next_colors_scale_index::AbstractVector{<:Integer},
        mask::Maybe{Union{AbstractVector{Bool}, BitVector, AbstractMatrix{Bool}, BitMatrix}} = nothing,
    )::ConfiguredColors

Apply the colors configuration to the colors data. The `mask` (if any) marks the shown entities; the hidden ones get no
categorical color, and are left out of the implicit range of the colors scale unless the scale `include_hidden` is set.
An empty categorical value gets the color of the empty value in the palette, which is the `empty_color` of
[`AutomaticColors`](@ref SomeGraphs.SomeGraphsSchema.AutomaticColors). If the palette has none, it gets no color.
"""
function configured_colors(;
    colors_configuration::ColorsConfiguration,
    colors_title::Maybe{AbstractString},
    colors_values::Maybe{Union{AbstractVector{<:Real}, AbstractVector{<:AbstractString}, AbstractMatrix{<:Real}}},
    next_colors_scale_index::AbstractVector{<:Integer},
    mask::Maybe{Union{AbstractVector{Bool}, BitVector, AbstractMatrix{Bool}, BitMatrix}} = nothing,
)::ConfiguredColors
    original_color_values = colors_values
    scaled_colors_palette = nothing

    colors_scale_index = nothing
    final_colors_range = nothing
    final_colors_values = nothing
    final_categorical_palette = nothing
    show_in_legend = false
    show_scale = false

    if colors_values isa AbstractVector{<:AbstractString}
        # Automatic colors are resolved here to an explicit categorical palette, so consumers that render the final
        # color values directly (unlike scatters, which draw one trace per category and let Plotly pick) get valid color
        # names.
        configured_palette = colors_configuration.palette
        palette = if configured_palette isa AutomaticColors
            empty_color = configured_palette.empty_color
            # Without an empty color, only the hidden entities may have an empty value, which needs no color.
            palette_values = empty_color === nothing ? non_empty_strings(colors_values) : colors_values
            julia_categorical_palette(palette_values; empty_color)  # NOJET
        else
            configured_palette
        end

        if palette isa CategoricalColors
            final_categorical_palette = palette
            palette_dict = categorical_colors_dict(palette)
            # The empty value has no legend entry, so a palette of only it has no legend.
            show_in_legend = colors_configuration.legend.show && any(name -> !isempty(name), keys(palette_dict))
            empty_value_color = get(palette_dict, "", NO_COLOR)
            @assert !(mask isa AbstractMatrix)
            final_colors_values = categorical_final_colors(
                Union{String, valtype(palette_dict)},
                palette,
                colors_values,
                empty_value_color,
                mask,
            )
        else
            @assert palette === nothing
            final_colors_values = colors_values
        end

    elseif colors_values isa AbstractArray{<:Real}
        show_scale = colors_configuration.legend.show
        colors_scale_index = next_colors_scale_index[1]
        next_colors_scale_index[1] += 1

        # A matrix is a heatmap's, whose color axis caps the colors at its range itself, so its values aren't clamped.
        final_colors_values =
            scale_axis_values(colors_configuration.scale, colors_values; clamp = !(colors_values isa AbstractMatrix))
        continuous_palette = colors_configuration.palette
        if continuous_palette isa ContinuousColors
            color_palette_values = Float32[entry[1] for entry in continuous_palette]
            scaled_colors_palette_values =
                scale_axis_values(colors_configuration.scale, color_palette_values)::Vector{Float32}
            implicit_scaled_colors_range =
                Range(; minimum = scaled_colors_palette_values[1], maximum = scaled_colors_palette_values[end])
            final_colors_range = final_scaled_range(implicit_scaled_colors_range, colors_configuration.scale)

            scale = implicit_scaled_colors_range.maximum - implicit_scaled_colors_range.minimum
            @assert scale > 0
            final_color_palette_values = (scaled_colors_palette_values .- implicit_scaled_colors_range.minimum) ./ scale
            final_color_palette_values[1] = 0
            final_color_palette_values[end] = 1
            scaled_colors_palette = palette_with_values(
                Tuple{Float32, fieldtype(eltype(continuous_palette), 2)},  # NOLINT
                final_color_palette_values,
                continuous_palette,
            )
        else
            ranged_values = range_values(colors_configuration.scale, final_colors_values, mask)
            # Validation rejects non-finite data, so reaching here means some validation was skipped or is incomplete.
            is_finite_range = all(value -> value !== nothing && isfinite(value), ranged_values)
            @assert is_finite_range "non-finite value in the colors range"
            implicit_scaled_colors_range = Range(; minimum = minimum(ranged_values), maximum = maximum(ranged_values))
            final_colors_range = final_scaled_range(implicit_scaled_colors_range, colors_configuration.scale)
        end
    end

    return ConfiguredColors(;
        colors_title,
        colors_configuration,
        colors_scale_index,
        original_color_values,
        final_colors_values,
        final_colors_range,
        final_categorical_palette,
        scaled_colors_palette,
        show_in_legend,
        show_scale,
    )
end

# The `strings` which are not empty.
function non_empty_strings(strings::AbstractVector{S})::Vector{S} where {S <: AbstractString}
    return S[value for value in strings if !isempty(value)]
end

# A `text` as a `String`. A function barrier for a `text` whose type isn't known where it is converted.
function as_string(text::AbstractString)::String
    return String(text)
end

# The number of entries of a `vector`. A function barrier for its type.
function vector_length(vector::AbstractVector)::Int
    return length(vector)
end

# The value of a `key` in a `dict` of a layout, or `nothing` if it has none. A function barrier for the type of the
# `dict`.
#
# This calls `get` with a `missing` default, not a `nothing` one, because of how Julia caches compiled code. Julia's own
# system image holds `get` of a `Dict{Any, Any}` with a `nothing` default, but only inferred, without native code. A
# package's cache can't add native code to a method the system image holds, so every session would compile it again,
# however often our workloads call it. `get` with a `missing` default isn't in the system image, so our cache keeps it.
function dict_value(dict::AbstractDict, key::Symbol)::Any
    value = get(dict, key, missing)
    return value === missing ? nothing : value
end

# The final color of each of the `colors_values`, as a vector of `T`: no color if the `mask` hides it, the
# `empty_value_color` if it is empty, and its color in the `palette` otherwise.
function categorical_final_colors(
    ::Type{T},
    palette::CategoricalColors,
    colors_values::AbstractVector{<:AbstractString},
    empty_value_color::AbstractString,
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}},
)::Vector{T} where {T <: AbstractString}
    palette_dict = categorical_colors_dict(palette)
    return T[
        if !prefer_data(mask, index, true)
            NO_COLOR
        elseif isempty(color)
            empty_value_color
        else
            palette_dict[color]
        end for (index, color) in enumerate(colors_values)
    ]
end

# The `values` paired with the colors of the entries of the `palette`, as a vector of `T`.
function palette_with_values(
    ::Type{T},
    values::AbstractVector{<:Real},
    palette::ContinuousColors,
)::Vector{T} where {T <: Tuple}
    return T[(value, entry[2]) for (value, entry) in zip(values, palette)]
end

# The color Plotly draws for a `value` on a color axis with a continuous `palette` over a `range` (the value and the
# range scaled, as Plotly gets them). Plotly clamps the value to the range (see `plotly_colors_range`). It blends the
# palette's colors linearly in RGB, and rounds each channel as JavaScript's `Math.round` does.
function plotly_continuous_color(palette::ContinuousColors, value::Real; range::Range)::String
    minimum, maximum = plotly_colors_range(range)
    fraction = clamp((value - minimum) / (maximum - minimum), 0, 1)
    low_color, high_color, blend = palette_segment(palette, fraction)
    low_rgb = convert(RGB{Float64}, parse(Colorant, low_color))
    high_rgb = convert(RGB{Float64}, parse(Colorant, high_color))
    hex_channels = String[]
    for channel in (red, green, blue)
        low_channel = round(Int, channel(low_rgb) * 255)
        high_channel = round(Int, channel(high_rgb) * 255)
        blended_channel = round(Int, low_channel + (high_channel - low_channel) * blend, RoundNearestTiesUp)
        push!(hex_channels, string(blended_channel; base = 16, pad = 2))
    end
    return "#" * join(hex_channels)
end

# The minimum and maximum of a color axis' `range` as Plotly uses them: it widens an empty range by 0.5 on each side.
function plotly_colors_range(range::Range)::Tuple{Float64, Float64}
    if range.minimum == range.maximum
        return (range.minimum - 0.5, range.maximum + 0.5)
    else
        return (range.minimum, range.maximum)
    end
end

# The name of the color scale Plotly uses for a color axis of a `range` which has no color scale of its own: its `Reds`
# if the (widened, see `plotly_colors_range`) range is all at or above 0, its `Blues` if all below, and its `RdBu` if it
# spans 0.
function plotly_default_colors_scale_name(range::Range)::String
    minimum, maximum = plotly_colors_range(range)
    if minimum * maximum < 0
        return "RdBu"
    elseif minimum >= 0
        return "Reds"
    else
        return "Blues"
    end
end

end  # module
