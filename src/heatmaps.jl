"""
Graphs for showing a 2D matrix.
"""
module Heatmaps

export AverageLinkage
export BandedAntiRobinsonTreeReorder
export ClusteredTree
export CompleteLinkage
export EntriesConfiguration
export EntriesTicks
export EntryOrder
export GivenOrder
export GivenTree
export GivenTreeOrder
export GroupsTicks
export GruvaeusWainerTreeReorder
export heatmap_cell_size
export heatmap_data_size
export heatmap_graph
export heatmap_placement
export HeatmapBottomLeft
export HeatmapBottomRight
export HeatmapGraph
export HeatmapGraphConfiguration
export HeatmapGraphData
export HeatmapGraphPlacement
export HeatmapLinkage
export HeatmapOrigin
export HeatmapSideConfiguration
export HeatmapSideData
export HeatmapTopLeft
export HeatmapTopRight
export OrderSource
export OrderTree
export RCompatibleTreeReorder
export reset_placement!
export reuse_placement!
export SameOrder
export SameTree
export SingleLinkage
export SlantedOrder
export SlantedPreSquaredOrder
export SubgroupsTicks
export TicksSource
export TreeSource
export WardLinkage
export WardPreSquaredLinkage

using ..Common
using ..Utilities
using ..Validations

using Clustering
using Distances
using PlotlyBase
using Slanter

import Base64

import ..Bars.push_annotations_traces!
import ..Bars.push_plotly_annotation!
import ..Common.SOME_GRAPHS_HOVERS_KEY
import ..Common.hover_lines_texts
import ..Common.validate_entities_order
import ..Common.validate_hover_lines_length
import ..Common.validate_hover_lines_size
import ..Common.visit_graph_fields
import ..Utilities.CATEGORICAL_LEGEND_ORDER
import ..Utilities.PixelPatches
import ..Utilities.PixelsSpent
import ..Utilities.SidePanelItem
import ..Utilities.add_pixel_patch!
import ..Utilities.add_pixel_scalar!
import ..Utilities.add_sub_graph_domain_pixel_patch!
import ..Utilities.affine_coefficients
import ..Utilities.annotations_names_anchor
import ..Utilities.configured_plot_pixel_size
import ..Utilities.data_gaps
import ..Utilities.data_leading_overheads
import ..Utilities.data_overheads
import ..Utilities.dict_value
import ..Utilities.finalize_layout
import ..Utilities.least_net_data_size
import ..Utilities.least_plot_pixel_size
import ..Utilities.legend_side_panel_items
import ..Utilities.set_layout_pixel_patches!
import ..Utilities.set_layout_ui_revision!
import ..Utilities.sub_graphs_overheads
import ..Utilities.trace_uid
import ..Utilities.with_field
import ..Validations.Maybe

"""
Specify what the tick labels of a heatmap side show.

  - `EntriesTicks` shows the names of the entries, if they have any.
  - `GroupsTicks` shows the groups of the entries. This requires the groups.
  - `SubgroupsTicks` shows the subgroups of the entries. This requires the subgroups.

A group (or a subgroup) gets one label for each run of its adjacent shown entries. The label is in the middle of the
run, between the centers of its first and last entries. A run of a subgroup also ends where the run of its group ends,
since a subgroup of one group is unrelated to the same subgroup of another. A numbered group is labelled by its
number, so a whole number has no decimal point.
"""
@enum TicksSource EntriesTicks GroupsTicks SubgroupsTicks

"""
Specify where the tree of a heatmap side comes from.

  - `GivenTree` uses the `hclust` of the arrangement.
  - `ClusteredTree` clusters the data (using the `linkage` and `metric`, and the `groups` and `arrange_by` of the
    arrangement).
  - `OrderTree` builds a tree around the target order (using `ehclust`), so the leaves are exactly the target order.
  - `SameTree` uses the tree of the other side. This can only be applied to square matrices and can't be specified for
    both sides.

A tree is needed when any field depends on one: the dendogram is shown, a `tree_source` is specified, the
`order_source` is `GivenTreeOrder` or a tree-reorder, or an `hclust` is given. Otherwise no tree is built.
"""
@enum TreeSource GivenTree ClusteredTree OrderTree SameTree

"""
Specify where the order of a heatmap side comes from.

  - `GivenTreeOrder` uses the leaves of the given tree, as they are.
  - `BandedAntiRobinsonTreeReorder`, `GruvaeusWainerTreeReorder` and `RCompatibleTreeReorder` are tree-reorders. They
    reorder the branches of the tree and use its leaves. `GruvaeusWainerTreeReorder` uses the Gruvaeus and Wainer
    method. `BandedAntiRobinsonTreeReorder` improves on it by the (slower) banded anti-Robinson method (see
    `ehclust`). `RCompatibleTreeReorder` reorders them the same (bad) way that `R`'s `hclust` does.
  - `GivenOrder` uses the `order` of the entities.
  - `EntryOrder` uses the entries as they are.
  - `SlantedOrder` and `SlantedPreSquaredOrder` slant the data (using `slanted_orders`). If both sides slant the
    entries the same way, they are slanted together; they can't slant the entries in different ways. A side which
    slants the entries on its own slants them against the final order of the other side. If the other side has
    `SameOrder`, both get the same slant of the entries, so the slanted side can't have an `arrange_by`.
    `SlantedOrder` squares the data, so a negative value weighs as much as its absolute value. The data of
    `SlantedPreSquaredOrder` can't be negative. With a log color scale, the data are the logs of the values (see
    [`ArrangementData`](@ref)).
  - `SameOrder` uses the order of the other side. This can only be applied to square matrices and can't be specified for
    both sides.

The last five name a target order. When a tree is needed, the branches of a given, same or clustered tree are reordered
toward the target (using `reorder_hclust`), so the final order only approximates the target. A clustered tree keeps
its numbered groups and subgroups in the order of their numbers, so the target only orders the entries within them, by
their order among the entries of the same numbered group and subgroup. An `OrderTree` is built around the target, so
the final order is the target.
"""
@enum OrderSource begin
    GivenTreeOrder
    BandedAntiRobinsonTreeReorder
    GruvaeusWainerTreeReorder
    RCompatibleTreeReorder
    GivenOrder
    EntryOrder
    SlantedOrder
    SlantedPreSquaredOrder
    SameOrder
end

"""
Specify the linkage to use when performing hierarchical clustering (`hclust` / `ehclust`). The default is `WardLinkage`.
"""
@enum HeatmapLinkage SingleLinkage AverageLinkage CompleteLinkage WardLinkage WardPreSquaredLinkage

"""
Specify where the origin (row 1 column 1) should be displayed. The Plotly default is `HeatmapBottomLeft`.
"""
@enum HeatmapOrigin HeatmapTopLeft HeatmapTopRight HeatmapBottomLeft HeatmapBottomRight

"""
    struct HeatmapGraphPlacement
        rows::SidePlacement
        columns::SidePlacement
    end

The computed [`SidePlacement`](@ref) of the rows and of the columns of a heatmap graph, as returned by
[`heatmap_placement`](@ref).
"""
struct HeatmapGraphPlacement
    rows::SidePlacement
    columns::SidePlacement
end

function Common.visit_graph_parts(visitor::Function, part::HeatmapGraphPlacement, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

"""
    @kwdef mutable struct HeatmapSideConfiguration <: Validated
        title::Maybe{String} = nothing
        title_font::FontConfiguration = FontConfiguration(; size = 14, is_bold = true)
        show_ticks::Bool = true
        ticks_angle::Maybe{Float32} = nothing
        ticks_font::FontConfiguration = FontConfiguration(; size = 12)
        alternate_names::Bool = false
        ticks_source::TicksSource = EntriesTicks
        annotations::AnnotationSize = AnnotationSize()
        annotations_font::FontConfiguration = FontConfiguration(; size = 12, is_bold = true)
        tree_source::Maybe{TreeSource} = nothing
        order_source::Maybe{OrderSource} = nothing
        linkage::Maybe{HeatmapLinkage} = nothing
        metric::Maybe{PreMetric} = nothing
        include_hidden::Bool = true
        groups_gap::Int = 5
        subgroups_gap::Int = 0
        dendogram_size::Int = 0
        dendogram_line::LineConfiguration = LineConfiguration()
        max_entries_per_pixel::Int = 10
    end

Configure one side (the rows or the columns) of a heatmap. The `title` is shown on the axis of the side, in the
`title_font`. The `annotations` are the sizes of the annotations shown next to the entries, and the `annotations_font`
is the font of their titles.

A side may have at most `max_entries_per_pixel` shown entries per pixel of its net data area (see
[`GraphSizes`](@ref)). A figure too small for this is an error, and a figure whose size isn't specified grows to fit
it.

The entries are labelled by their names from the [`HeatmapSideData`](@ref), if they have any. Set `show_ticks` to
`false` to leave them unlabelled, which is what a side holding thousands of entries wants; the names are still the
first line of each hover. By default the labels are shown horizontally, and `ticks_angle` rotates them (relative to the
axis, as in [`AxisConfiguration`](@ref)). The titles of the other side's annotations line up with these labels, so they
follow a set `ticks_angle` too. By default, a title below an annotation stands up, so the titles of neighbouring
annotations don't overlap. The `ticks_font` is the font of the labels. A smaller size fits more labels.

If `alternate_names` is set, every other label is on the opposite side of the heatmap. In the shown order, the 1st, 3rd,
... are on the usual side (left of the rows, below the columns), and the 2nd, 4th, ... on the opposite side (right of
the rows, above the columns), outside the dendogram. Each label stays next to its entry, so labels have twice the room
of an entry. This requires `show_ticks`.

The `ticks_source` may label the groups or the subgroups of the entries instead of their names (see
[`TicksSource`](@ref)). The names are still the first line of each hover. The `show_ticks`, `ticks_angle`, `ticks_font`
and `alternate_names` apply to these labels too. Labelling the groups or the subgroups requires `show_ticks`.

The layout of the side is an order, and optionally a tree for the dendogram. The `tree_source` says where the tree comes
from (see [`TreeSource`](@ref)) and the `order_source` says where the order comes from (see [`OrderSource`](@ref)). A
tree is needed when any field depends on one: the dendogram is shown, a `tree_source` is specified, the `order_source`
is `GivenTreeOrder` or a tree-reorder, or an `hclust` is given in the arrangement. Otherwise no tree is built, and
specifying `linkage` or `metric` is an error. Nothing that is specified is ever ignored.

"Toward the target" means the branches of the tree are reordered to be as close as possible to the target order, so the
final order is the leaves and only approximates the target. "Around the target" means the tree is built so that its
leaves are exactly the target.

| tree source   | `hclust`  | order source     | `order`      | final tree, when needed                                                              | final order               |
|:------------- |:--------- |:---------------- |:------------ |:------------------------------------------------------------------------------------ |:------------------------- |
| Given         | required  | `GivenTreeOrder` | forbidden    | given                                                                                | leaves, as is             |
| Given         | required  | tree-reorder     | forbidden    | INVALID: Clustering.jl has no public way to reorder the branches of an existing tree |                           |
| Given         | required  | target-order     | `GivenOrder` | given                                                                                | leaves, toward the target |
| Same          | forbidden | `GivenTreeOrder` | forbidden    | the other side's                                                                     | leaves, as is             |
| Same          | forbidden | tree-reorder     | forbidden    | INVALID, as for Given                                                                |                           |
| Same          | forbidden | target-order     | `GivenOrder` | the other side's                                                                     | leaves, toward the target |
| Clustered     | forbidden | tree-reorder     | forbidden    | clustered                                                                            | leaves, reordered         |
| Clustered     | forbidden | target-order     | `GivenOrder` | clustered                                                                            | leaves, toward the target |
| Order         | forbidden | target-order     | `GivenOrder` | around the target                                                                    | the target                |
| (none)        | forbidden | target-order     | `GivenOrder` |                                                                                      | the target                |
| anything else |           |                  |              | INVALID                                                                              |                           |

The `order` column says which order source requires the `order` data; the other sources forbid it. In both tables, the
`order` is the `order` of the entities, or the order given by the `order_by` values of the arrangement (see
[`ArrangementData`](@ref)). The invalid
remainder is `GivenTreeOrder` without a given or same tree, `OrderTree` with `GivenTreeOrder` or a tree-reorder, which
is circular, and a tree-reorder of a given or same tree, which is not implemented.

A `SameTree` copying the tree of a side which slants the entries on its own is also circular, if that side has an
`OrderTree`, or if this side has `GivenTreeOrder`.

`SameOrder` is a plain target-order. With `SameTree` it copies the layout of the other side; with `OrderTree` it builds
this side's tree around the other's order; with `ClusteredTree` it clusters toward it.

Both sources default to `nothing`, which infers them from what is given:

| `order` given | `hclust` given | tree needed | tree source     | order source                |
|:------------- |:-------------- |:----------- |:--------------- |:--------------------------- |
| no            | no             | no          | (none)          | `EntryOrder`                |
| no            | no             | yes         | `ClusteredTree` | `GruvaeusWainerTreeReorder` |
| yes           | no             | no          | (none)          | `GivenOrder`                |
| yes           | no             | yes         | `OrderTree`     | `GivenOrder`                |
| no            | yes            | always      | `GivenTree`     | `GivenTreeOrder`            |
| yes           | yes            | always      | `GivenTree`     | `GivenOrder`                |

One source may be inferred while the other is explicit. An `order` with an explicit `ClusteredTree` infers `GivenOrder`
(cluster, then toward the given order). An explicit `SlantedOrder` with a dendogram infers `OrderTree`. An explicit
`SameOrder` with a tree needed and nothing given infers `SameTree`. An explicit `SameTree` infers `SameOrder`.

A `ClusteredTree` or an `OrderTree` is built using the `linkage` (by default, `WardLinkage`) and the `metric` (by
default, `Euclidean`). Neither applies to a `GivenTree` or a `SameTree`, so specifying them for one is an error.

By default, a computed clustering sees all the entries of the side, hidden ones included, so hiding some entries does
not move the rest. Set `include_hidden` to `false` to cluster the shown entries only. Either way the resulting order and
tree (see [`heatmap_placement`](@ref)) describe all the entries; when the hidden ones were left out of the clustering,
they come last, joined to the root of the tree. This has no effect on an `Hclust` given in the data, which is used as
is. It also doesn't move a given order or the entry order of a side without a tree, which are used as is.

The placement of a side (its order, and its tree if it has one) is computed from these, and from nothing else:

| A side's placement reads                               | When                                                                                      |
|:------------------------------------------------------ |:----------------------------------------------------------------------------------------- |
| its `tree_source`, `order_source` and `dendogram_size` | always, since they decide its sources (see the tables above)                              |
| its `order`, or its `order_by` values                  | always, since they make its order source `GivenOrder`                                     |
| its `hclust`                                           | always, since it makes its tree source `GivenTree`                                        |
| its `linkage` and `metric`                             | when it builds a tree (`ClusteredTree` or `OrderTree`)                                    |
| its groups and subgroups                               | when it builds a `ClusteredTree`                                                          |
| its `arrange_by`, or else the `matrix`                 | when it builds a tree, or slants the entries                                              |
| its `mask` and `include_hidden`                        | when it has a `mask` and no `hclust`, and doesn't copy the other side                     |
| the other side's `mask`, `include_hidden` and `hclust` | when it reads the `matrix`, and the other side has a `mask` and doesn't copy this side    |
| the other side's `arrange_by`, or else the `matrix`    | when both sides slant the entries together                                                |
| the other side's final order, and final tree if any    | when it copies them (`SameOrder`, `SameTree`), or slants against the other's final order  |
| the other side's tree as built, before its order       | when it copies it (`SameTree`), and the other side slants against this side's final order |
| the other side's sources                               | when they decide how the sides are tied: by a `SameOrder` or a `SameTree`, or by slanting |

The `matrix` is read as its colors show it (see [`ArrangementData`](@ref)). With a `log_base` in the colors `scale`, a
side reads the log of each value plus the `log_regularization`. So reading the `matrix` also reads the `log_base` and
the `log_regularization` of the colors `scale`.

Both sides slant the entries together when both are slanted the same way (`SlantedOrder` or `SlantedPreSquaredOrder`)
by the same values: both by the `matrix`, or both by the same `arrange_by`. Otherwise a slanted side with no
`arrange_by` slants against the final order of the other side, unless the other side copies its order, or slants the
entries on its own too.

A side is cut when it has a `mask`, `include_hidden` is false, and it has no `hclust`, whatever its sources. A side
copying the other one is cut as the side it copies, so it can't specify its own `include_hidden`. The hidden entries of
a cut side are left out of the placement of both sides (their clustering and slanting).

So a side keeps its placement as long as nothing it reads changes. A side which copies or follows the other one only
reads the other side's results. Changing it alone doesn't change the other side, unless the change alters its sources.
The sources of a side decide what the other side computes: for example, a slanted side computes its order with the other
side when the other side copies it.

Apart from a tree-reorder of a given or same tree, which is not implemented, the forbidden combinations are those in
which a side would read something computed from itself. Both sides can't copy each other. A side with an `OrderTree`
can't take its order from its tree (`GivenTreeOrder` or a tree-reorder), since the tree is built around the order. A
`SameTree` can't copy the tree of a side which slants against this side's final order, if that tree is an `OrderTree`
(built around that order), or if this side's order is `GivenTreeOrder` (the leaves of the copied tree).

If groups are specified for the entries in the [`HeatmapSideData`](@ref), they can be used to constrain the clustering,
and/or to create visible gaps in the heatmap (between entries of different groups). The `groups_gap` is the width of
the blank gap between adjacent entries of different groups, in pixels. A gap of 0 is not shown.

If subgroups are also specified, they are a second, finer level of grouping nested in the groups; each group is
contiguous, and within it each subgroup is contiguous. Their `subgroups_gap` works the same way, and defaults to 0
because the usual reason to specify subgroups is to constrain the clustering rather than to show gaps. A positive
`subgroups_gap` requires subgroups.

Groups (or subgroups) which have no effect are rejected. If the side is not clustered, they must be shown with a gap, or
by the tick labels. The labels of the subgroups also show the groups.
Likewise, an `arrange_by` matrix (in the [`HeatmapSideData`](@ref)) must have an effect.

The gaps are exact when the figure's size is set. Otherwise they are converted using Plotly's default size, and then
grow and shrink with the plot when it is resized, as the entries do.

Each level is placed independently: a level specified by numbers is laid out in the order of these numbers, and a level
specified by names is laid out by the clustering. Numbering both levels therefore lays the entries out in the order of
their (group, subgroup) pair, and numbering just the groups keeps the groups in a fixed order while clustering the
subgroups inside each of them.

If you specify a positive `dendogram_size`, the tree (see above) is shown to the side of the data. The size is in
pixels. The default of 0 shows no dendogram.

If a dendogram tree is shown, the `dendogram_line` can be used to control it. The default color is black. The
`is_filled` field shouldn't be set as it has no meaning here.
"""
@kwdef mutable struct HeatmapSideConfiguration <: Validated
    title::Maybe{String} = nothing
    title_font::FontConfiguration = FontConfiguration(; size = 14, is_bold = true)
    show_ticks::Bool = true
    ticks_angle::Maybe{Float32} = nothing
    ticks_font::FontConfiguration = FontConfiguration(; size = 12)
    alternate_names::Bool = false
    ticks_source::TicksSource = EntriesTicks
    annotations::AnnotationSize = AnnotationSize()
    annotations_font::FontConfiguration = FontConfiguration(; size = 12, is_bold = true)
    tree_source::Maybe{TreeSource} = nothing
    order_source::Maybe{OrderSource} = nothing
    linkage::Maybe{HeatmapLinkage} = nothing
    metric::Maybe{PreMetric} = nothing
    include_hidden::Bool = true
    groups_gap::Int = 5
    subgroups_gap::Int = 0
    dendogram_size::Int = 0
    dendogram_line::LineConfiguration = LineConfiguration()
    max_entries_per_pixel::Int = 10
end

function Common.visit_graph_parts(visitor::Function, part::HeatmapSideConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, configuration::HeatmapSideConfiguration)::Nothing
    validate_field(context, "annotations", configuration.annotations)
    validate_field(context, "annotations_font", configuration.annotations_font)
    validate_field(context, "dendogram_line", configuration.dendogram_line)

    if configuration.ticks_angle !== nothing
        validate_in(context, "ticks_angle") do
            validate_is_finite(context, configuration.ticks_angle)
            validate_is_at_least(context, configuration.ticks_angle, -90)
            validate_is_at_most(context, configuration.ticks_angle, 90)
            return nothing
        end
    end

    if configuration.alternate_names && !configuration.show_ticks
        throw(ArgumentError("can't specify $(location(context)).alternate_names w/o $(location(context)).show_ticks"))
    end
    if configuration.ticks_source != EntriesTicks && !configuration.show_ticks
        throw(
            ArgumentError(
                "can't specify $(location(context)).ticks_source: $(configuration.ticks_source) " *
                "w/o $(location(context)).show_ticks",
            ),
        )
    end

    validate_field(context, "title_font", configuration.title_font)
    validate_field(context, "ticks_font", configuration.ticks_font)
    validate_in(context, "groups_gap") do
        return validate_is_at_least(context, configuration.groups_gap, 0)
    end
    validate_in(context, "subgroups_gap") do
        return validate_is_at_least(context, configuration.subgroups_gap, 0)
    end
    validate_in(context, "dendogram_size") do
        return validate_is_at_least(context, configuration.dendogram_size, 0)
    end
    validate_in(context, "max_entries_per_pixel") do
        return validate_is_above(context, configuration.max_entries_per_pixel, 0)
    end

    dendogram_line = configuration.dendogram_line
    if dendogram_line.is_filled
        throw(ArgumentError("can't specify heatmap $(location(context)).dendogram_line.is_filled"))
    end

    if configuration.dendogram_size == 0 &&
       (dendogram_line.width !== nothing || dendogram_line.style != SolidLine || dendogram_line.color !== nothing)
        throw(ArgumentError(chomp("""
                                  can't specify heatmap $(location(context)).dendogram_line.*
                                  without $(location(context)).dendogram_size
                                  """)))
    end

    return nothing
end

"""
    @kwdef mutable struct EntriesConfiguration <: Validated
        colors::ColorsConfiguration = ColorsConfiguration()
    end

Configure the entries of a heatmap. The `colors` map the values of the entries to colors. Due to Plotly's limitations,
only continuous color palettes are supported, and a `fixed` color can't be specified.
"""
@kwdef mutable struct EntriesConfiguration <: Validated
    colors::ColorsConfiguration = ColorsConfiguration()
end

function Common.visit_graph_parts(visitor::Function, part::EntriesConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, configuration::EntriesConfiguration)::Nothing
    validate_field(context, "colors", configuration.colors)

    if configuration.colors.fixed !== nothing
        throw(ArgumentError("can't specify heatmap $(location(context)).colors.fixed"))
    end

    if configuration.colors.palette isa CategoricalColors
        throw(ArgumentError("can't specify heatmap categorical $(location(context)).colors.palette"))
    end

    return nothing
end

"""
    @kwdef mutable struct HeatmapGraphConfiguration <: AbstractGraphConfiguration
        figure::FigureConfiguration = FigureConfiguration()
        entries::EntriesConfiguration = EntriesConfiguration()
        rows::HeatmapSideConfiguration = HeatmapSideConfiguration()
        columns::HeatmapSideConfiguration = HeatmapSideConfiguration()
        origin::HeatmapOrigin = HeatmapBottomLeft
        final_placement::Maybe{HeatmapGraphPlacement} = nothing
    end

Configure a graph showing a heatmap.

This displays a matrix of values using a rectangle at each position. Due to Plotly's limitations, you still to manually
tweak the graph size for best results; there's no way to directly control the width and height of the rectangles.

The `entries` configure the entries (see [`EntriesConfiguration`](@ref)); the `rows` and `columns` configure each side
(see [`HeatmapSideConfiguration`](@ref)).

The `final_placement` caches the computed placement of the rows and the columns; access it through the graph's
`placement` (e.g., for generating other graphs in an identical placement). It is computed once, whether the graph's
figure is generated or its placement is asked for first.

!!! note

    Nothing detects that the cache went stale. Call [`reset_placement!`](@ref) if anything it was computed from is
    changed after it was computed - that is, the `tree_source`, `order_source`, `linkage`, `metric`, `dendogram_size`
    and `include_hidden` of the sides configuration, and the `entries.matrix`, the `order` (and, when not
    `include_hidden`, the `mask`) of the sides entities and their `arrangement`. The groups are easy to forget: they
    constrain the clustering, so saving the same graph twice, grouped differently each time, silently reuses the
    placement of the first grouping unless the cache is reset in between.
"""
@kwdef mutable struct HeatmapGraphConfiguration <: AbstractGraphConfiguration
    figure::FigureConfiguration = FigureConfiguration()
    entries::EntriesConfiguration = EntriesConfiguration()
    rows::HeatmapSideConfiguration = HeatmapSideConfiguration()
    columns::HeatmapSideConfiguration = HeatmapSideConfiguration()
    origin::HeatmapOrigin = HeatmapBottomLeft
    final_placement::Maybe{HeatmapGraphPlacement} = nothing
end

function Common.visit_graph_parts(visitor::Function, part::HeatmapGraphConfiguration, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, configuration::HeatmapGraphConfiguration)::Nothing
    validate_field(context, "figure", configuration.figure)
    validate_field(context, "entries", configuration.entries)
    validate_field(context, "rows", configuration.rows)
    validate_field(context, "columns", configuration.columns)

    return nothing
end

"""
    @kwdef mutable struct HeatmapSideData
        entities::VectorEntitiesData = VectorEntitiesData()
        arrangement::ArrangementData = ArrangementData()
        annotations::Vector{AnnotationData} = AnnotationData[]
        annotations_order::Maybe{Vector{Int32}} = nothing
    end

The data of one side (the rows or the columns) of a [`HeatmapGraphData`](@ref). The `entities` hold the names, hovers,
mask and order of the entries; their names are shown as the tick labels (unless the `ticks_source` of the side
configuration says otherwise), titled by the `title` of the side configuration. The `arrangement` holds what else the
entries are arranged by. The `annotations` are shown next to the entries, in reading order: the rows' annotations left
to right, and the columns' annotations top to bottom. If `annotations_order` is specified, they are shown in that order;
it describes all the annotations, including the ones that are not `is_shown`.

Hidden entries (see the mask of [`VectorEntitiesData`](@ref)) are not drawn, but they are still part of the data: the
clustering sees them (unless the `include_hidden` of the side configuration is `false`), and the order (a permutation or
a tree) always describes all the entries, hidden ones included. This way the order computed for one graph (see
[`heatmap_placement`](@ref)) can be given to another graph of the same data, whether or not the two hide the same
entries. At least one entry must be shown.
"""
@kwdef mutable struct HeatmapSideData
    entities::VectorEntitiesData = VectorEntitiesData()
    arrangement::ArrangementData = ArrangementData()
    annotations::Vector{AnnotationData} = AnnotationData[]
    annotations_order::Maybe{Vector{Int32}} = nothing
end

function Common.visit_graph_parts(visitor::Function, part::HeatmapSideData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

# Validate the data of the `name` (rows or columns) side of a heatmap with `n_entries`. The context is that of the whole
# graph data, so the messages can refer to the entries.
function Validations.validate(
    context::ValidationContext,
    side::HeatmapSideData,
    name::AbstractString,
    n_entries::Integer,
)::Nothing
    base = "entries.matrix.$(name)"

    validate_vector_length(context, "$(name).entities.names", side.entities.names, base, n_entries)
    validate_hover_lines_length(context, "$(name).entities", side.entities.hover_lines, base, n_entries)
    validate_vector_length(context, "$(name).entities.mask", side.entities.mask, base, n_entries)
    validate_mask_is_not_empty(context, "$(name).entities.mask", side.entities.mask)

    validate_entities_order(context, "$(name).entities", side.entities, base, n_entries; is_ordered = true)
    arrangement = side.arrangement
    hclust = arrangement.hclust
    if hclust !== nothing
        validate_vector_length(context, "$(name).arrangement.hclust.order", hclust.order, base, n_entries)
    end

    for (field, values_data) in (("groups", arrangement.groups), ("subgroups", arrangement.subgroups))
        validate_vector_length(context, "$(name).arrangement.$(field).vector", values_data.vector, base, n_entries)
        validate_vector_is_finite(context, "$(name).arrangement.$(field).vector", values_data.vector)
        if values_data.title !== nothing
            throw(ArgumentError("can't specify heatmap $(location(context)).$(name).arrangement.$(field).title"))
        end
    end

    order_by = arrangement.order_by
    validate_vector_length(context, "$(name).arrangement.order_by.vector", order_by.vector, base, n_entries)
    validate_numeric_values(context, "$(name).arrangement.order_by.vector", order_by.vector)
    if order_by.title !== nothing
        throw(ArgumentError("can't specify heatmap $(location(context)).$(name).arrangement.order_by.title"))
    end
    if order_by.vector !== nothing && side.entities.order !== nothing
        throw(
            ArgumentError(
                "can't specify heatmap $(location(context)).$(name).arrangement.order_by.vector" *
                " with $(name).entities.order",
            ),
        )
    end

    # The subgroups of a side are a second, finer level of grouping, so they only make sense together with the groups.
    # A subgroup is nested in its group, so the same subgroup in two different groups is two different subgroups;
    # there's no need for the subgroups to be unique.
    if arrangement.subgroups.vector !== nothing && arrangement.groups.vector === nothing
        throw(
            ArgumentError(
                "can't specify heatmap $(location(context)).$(name).arrangement.subgroups.vector" *
                " without $(name).arrangement.groups.vector",
            ),
        )
    end

    validate_matrix_dimension(
        context,
        "$(name).arrangement.arrange_by",
        arrangement.arrange_by,
        name == "rows" ? 1 : 2,
        base,
        n_entries,
    )
    validate_matrix_is_finite(context, "$(name).arrangement.arrange_by", arrangement.arrange_by)

    validate_vector_length(
        context,
        "$(name).annotations_order",
        side.annotations_order,
        "$(name).annotations",
        length(side.annotations),
    )

    validate_vector_entries(context, "$(name).annotations", side.annotations) do _, annotation
        validate(context, annotation, base, n_entries, side.entities.mask)
        return nothing
    end

    return nothing
end

"""
    @kwdef mutable struct HeatmapGraphData <: AbstractGraphData
        figure_title::Maybe{String} = nothing
        entries::MatrixValuesData = MatrixValuesData()
        cells::MatrixEntitiesData = MatrixEntitiesData()
        rows::HeatmapSideData = HeatmapSideData()
        columns::HeatmapSideData = HeatmapSideData()
    end

The data for a graph showing a heatmap (matrix) of entries.

This is shown as a 2D image where each matrix entry is a small rectangle with some color. Due to Plotly limitation,
colors must be continuous. The `entries` values are required; their title is the title of the colors scale. The `cells`
hold the hovers of the entries. The hover for each rectangle is a combination of the hovers of the cell, of its row and
of its column.

The `rows` and `columns` hold the data of each side (see [`HeatmapSideData`](@ref)). A cell is shown if both its row
and its column are shown; there is no mask of its own. The values of the hidden cells still take part in the range of
the colors scale, unless `include_hidden` is disabled in the `entries.colors.scale` of the configuration.

The `order` of the entities of each side and the `hclust` of its arrangement (see [`ArrangementData`](@ref)) take part
in the layout of the side as described in [`HeatmapSideConfiguration`](@ref). The `groups` and `subgroups` of the
arrangement constrain a `ClusteredTree`. They can still be specified to denote gaps in the heatmap, even when they do
not impact the tree and/or order.
"""
@kwdef mutable struct HeatmapGraphData <: AbstractGraphData
    figure_title::Maybe{String} = nothing
    entries::MatrixValuesData = MatrixValuesData()
    cells::MatrixEntitiesData = MatrixEntitiesData()
    rows::HeatmapSideData = HeatmapSideData()
    columns::HeatmapSideData = HeatmapSideData()
end

function Common.visit_graph_parts(visitor::Function, part::HeatmapGraphData, visited::Base.IdSet)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

function Validations.validate(context::ValidationContext, data::HeatmapGraphData)::Nothing
    values = data.entries.matrix
    if values === nothing
        throw(ArgumentError("must specify $(location(context)).entries.matrix"))
    end
    n_rows, n_columns = Core.invokelatest(matrix_size, values)::Tuple{Int, Int}

    validate_matrix_is_not_empty(context, "entries.matrix", values)
    validate_matrix_is_finite(context, "entries.matrix", values)
    validate_hover_lines_size(context, "cells", data.cells.hover_lines, "entries.matrix", (n_rows, n_columns))

    validate(context, data.rows, "rows", n_rows)
    validate(context, data.columns, "columns", n_columns)

    return nothing
end

"""
A graph showing a heatmap. See [`HeatmapGraphData`](@ref) and [`HeatmapGraphConfiguration`](@ref).
"""
const HeatmapGraph = Graph{HeatmapGraphData, HeatmapGraphConfiguration}

"""
    function heatmap_graph(;
        [figure_title::Maybe{AbstractString} = nothing,
        entries::MatrixValuesData = MatrixValuesData(),
        cells::MatrixEntitiesData = MatrixEntitiesData(),
        rows::HeatmapSideData = HeatmapSideData(),
        columns::HeatmapSideData = HeatmapSideData(),
        configuration::HeatmapGraphConfiguration = HeatmapGraphConfiguration()]
    )::HeatmapGraph

Create a [`HeatmapGraph`](@ref) by initializing only the [`HeatmapGraphData`](@ref) fields (with an optional
[`HeatmapGraphConfiguration`](@ref)).
"""
function heatmap_graph(;
    figure_title::Maybe{AbstractString} = nothing,
    entries::MatrixValuesData = MatrixValuesData(),
    cells::MatrixEntitiesData = MatrixEntitiesData(),
    rows::HeatmapSideData = HeatmapSideData(),
    columns::HeatmapSideData = HeatmapSideData(),
    configuration::HeatmapGraphConfiguration = HeatmapGraphConfiguration(),
)::HeatmapGraph
    return HeatmapGraph(HeatmapGraphData(; figure_title, entries, cells, rows, columns), configuration)
end

# The cells whose values take part in the colors range. A cell is shown if both its row and its column are shown; there
# is no mask of its own. This is `nothing` unless the range is restricted to the shown cells, so the matrix is only
# built when it can make a difference.
function shown_cells_mask(graph::HeatmapGraph)::Maybe{Union{AbstractMatrix{Bool}, BitMatrix}}
    if graph.configuration.entries.colors.scale.include_hidden
        return nothing
    end

    rows_mask = graph.data.rows.entities.mask
    columns_mask = graph.data.columns.entities.mask
    if rows_mask === nothing && columns_mask === nothing
        return nothing
    end

    n_rows, n_columns = Core.invokelatest(matrix_size, entries_values(graph))::Tuple{Int, Int}
    return (rows_mask === nothing ? trues(n_rows) : rows_mask) .&
           transpose(columns_mask === nothing ? trues(n_columns) : columns_mask)
end

# The annotations of a side which are actually drawn, in the order they are drawn in.
function side_annotations(side::HeatmapSideData)::AbstractVector{AnnotationData}
    return displayed_annotations(side.annotations, side.annotations_order)
end

# The entries values of a validated heatmap graph.
function entries_values(graph::HeatmapGraph)::AbstractMatrix{<:Real}
    values = graph.data.entries.matrix
    @assert values !== nothing
    return values
end

# The values a side without an `arrange_by` is clustered and slanted by: the entries values as their colors show them.
# With a `log_base`, these are the logs of the values plus the `log_regularization`.
function arranging_values(graph::HeatmapGraph)::AbstractMatrix{<:Real}
    values = entries_values(graph)
    scale = graph.configuration.entries.colors.scale
    if scale.log_base === Log2Base
        return log2.(values .+ scale.log_regularization)
    elseif scale.log_base === Log10Base
        return log10.(values .+ scale.log_regularization)
    else
        return values
    end
end

# The resolved sources of the layout of a side. The tree source is `nothing` when no tree is needed.
struct SideSources
    tree_source::Maybe{TreeSource}
    order_source::OrderSource
end

# Whether an order source is a tree-reorder: the leaves of the tree after its branches are reordered.
function is_tree_reorder(order_source::OrderSource)::Bool
    return order_source in (BandedAntiRobinsonTreeReorder, GruvaeusWainerTreeReorder, RCompatibleTreeReorder)
end

# Whether an order source is the leaves of the tree, so it needs a tree.
function is_tree_order(order_source::OrderSource)::Bool
    return order_source == GivenTreeOrder || is_tree_reorder(order_source)
end

# Whether an order source names a target order that is slanted.
function is_slanted_order(order_source::OrderSource)::Bool
    return order_source in (SlantedOrder, SlantedPreSquaredOrder)
end

# Whether a side slants the entries on its own, against the final order of the other side. This is the case when it
# has no `arrange_by`, isn't slanted together with the other side (which slants the entries too), and doesn't share
# its order with it.
function is_entries_slant_following(
    side_data::HeatmapSideData,
    sources::SideSources,
    other_side_data::HeatmapSideData,
    other_sources::SideSources,
)::Bool
    return is_slanted_order(sources.order_source) &&
           side_data.arrangement.arrange_by === nothing &&
           other_sources.order_source != SameOrder &&
           !(is_slanted_order(other_sources.order_source) && other_side_data.arrangement.arrange_by === nothing)
end

# The order of the entries of a side given in its data: the `order` of its entities, or else its `order_by` values,
# sorted (`sortperm` is stable, so equal values keep the order of their entries).
function given_entities_order(side_data::HeatmapSideData)::Maybe{AbstractVector{<:Integer}}
    order_by = numeric_values(side_data.arrangement.order_by)
    if order_by === nothing
        return side_data.entities.order
    else
        return sorted_order(order_by)
    end
end

# The order which sorts `values` (stably). A function barrier for their type.
function sorted_order(values::AbstractVector{<:Real})::Vector{Int}
    return sortperm(values)
end

# Resolve the sources of the layout of a side, inferring the unspecified ones from what is given as described in
# `HeatmapSideConfiguration`. This does not validate the result against the data; `validate_graph` does.
function side_sources(side_data::HeatmapSideData, side_configuration::HeatmapSideConfiguration)::SideSources
    is_order_given = side_data.entities.order !== nothing || side_data.arrangement.order_by.vector !== nothing
    is_hclust_given = side_data.arrangement.hclust !== nothing
    tree_source = side_configuration.tree_source
    order_source = side_configuration.order_source

    if order_source === nothing
        if is_order_given
            order_source = GivenOrder
        elseif tree_source == SameTree
            order_source = SameOrder
        elseif tree_source == GivenTree || is_hclust_given
            order_source = GivenTreeOrder
        elseif tree_source == ClusteredTree || (tree_source != OrderTree && side_configuration.dendogram_size > 0)
            order_source = GruvaeusWainerTreeReorder
        else
            order_source = EntryOrder
        end
    end

    if tree_source === nothing &&
       (side_configuration.dendogram_size > 0 || is_hclust_given || is_tree_order(order_source))
        if is_hclust_given
            tree_source = GivenTree
        elseif order_source == SameOrder
            tree_source = SameTree
        elseif is_tree_order(order_source)
            tree_source = ClusteredTree
        else
            tree_source = OrderTree
        end
    end

    return SideSources(tree_source, order_source)
end

function Common.validate_graph(graph::HeatmapGraph)::Nothing
    values = entries_values(graph)

    validate_colors(
        ValidationContext(["graph.data.entries.matrix"]),
        values,
        ValidationContext(["graph.configuration.entries.colors"]),
        graph.configuration.entries.colors,
    )

    rows_sources = side_sources(graph.data.rows, graph.configuration.rows)
    columns_sources = side_sources(graph.data.columns, graph.configuration.columns)

    rows_same_source = same_source(graph.configuration.rows)
    columns_same_source = same_source(graph.configuration.columns)
    if rows_same_source !== nothing && columns_same_source !== nothing
        throw(ArgumentError(chomp("""
                                  can't specify both heatmap graph.configuration.rows.$(rows_same_source)
                                  and heatmap graph.configuration.columns.$(columns_same_source)
                                  """)))
    end

    n_rows, n_columns = Core.invokelatest(matrix_size, values)::Tuple{Int, Int}
    if n_rows != n_columns
        for (name, side_same_source) in (("rows", rows_same_source), ("columns", columns_same_source))
            if side_same_source !== nothing
                throw(ArgumentError(chomp("""
                                          can't specify heatmap graph.configuration.$(name).$(side_same_source)
                                          for a non-square matrix: $(n_rows) rows x $(n_columns) columns
                                          """)))
            end
        end
    end

    validate_side_sources("rows", graph.data.rows, graph.configuration.rows, rows_sources, "columns", columns_sources)
    validate_side_sources(
        "columns",
        graph.data.columns,
        graph.configuration.columns,
        columns_sources,
        "rows",
        rows_sources,
    )

    validate_slant("rows", graph.data.rows, rows_sources, "columns", graph.data.columns, columns_sources)
    validate_slant("columns", graph.data.columns, columns_sources, "rows", graph.data.rows, rows_sources)

    validate_pre_squared_slant("rows", graph, graph.data.rows, rows_sources)
    validate_pre_squared_slant("columns", graph, graph.data.columns, columns_sources)

    return nothing
end

# Validate the slant of a side against the other side.
function validate_slant(
    name::AbstractString,
    side_data::HeatmapSideData,
    sources::SideSources,
    other_name::AbstractString,
    other_side_data::HeatmapSideData,
    other_sources::SideSources,
)::Nothing
    order_source = sources.order_source
    other_order_source = other_sources.order_source
    if is_slanted_order(order_source) &&
       is_slanted_order(other_order_source) &&
       order_source != other_order_source &&
       side_data.arrangement.arrange_by === nothing &&
       other_side_data.arrangement.arrange_by === nothing
        throw(ArgumentError(chomp("""
                                  can't specify heatmap graph.configuration.$(name).order_source: $(order_source)
                                  with graph.configuration.$(other_name).order_source: $(other_order_source)
                                  for the same graph.data.entries.matrix
                                  """)))
    end

    # The same order for both sides is computed from the entries matrix, whose rows and columns are the same entries.
    if is_slanted_order(order_source) && other_order_source == SameOrder && side_data.arrangement.arrange_by !== nothing
        throw(ArgumentError(chomp("""
                                  can't specify heatmap graph.data.$(name).arrangement.arrange_by
                                  for graph.configuration.$(name).order_source: $(order_source)
                                  with graph.configuration.$(other_name).order_source: SameOrder
                                  """)))
    end

    # The other side copies the tree of this side, whose slant follows the order of the other side. This is a cycle if
    # this side builds its tree around its slant, or if the order of the other side is the leaves of the copied tree.
    if is_entries_slant_following(side_data, sources, other_side_data, other_sources) &&
       other_sources.tree_source == SameTree &&
       (sources.tree_source == OrderTree || other_order_source == GivenTreeOrder)
        throw(ArgumentError(chomp("""
                                  can't specify heatmap graph.configuration.$(other_name).tree_source: SameTree
                                  with graph.configuration.$(other_name).order_source: $(other_order_source)
                                  for graph.configuration.$(name).tree_source: $(sources.tree_source)
                                  with graph.configuration.$(name).order_source: $(order_source)
                                  """)))
    end

    return nothing
end

# Validate that the data of a pre-squared slant of a side is not negative. Without an `arrange_by`, this is the data as
# the colors show it (see `arranging_values`).
function validate_pre_squared_slant(
    name::AbstractString,
    graph::HeatmapGraph,
    side_data::HeatmapSideData,
    sources::SideSources,
)::Nothing
    if sources.order_source == SlantedPreSquaredOrder
        arrange_by = side_data.arrangement.arrange_by
        if arrange_by === nothing
            data = arranging_values(graph)
        else
            data = arrange_by
        end
        negative_index = findfirst(<(0), data)
        if negative_index !== nothing
            row_index, column_index = Tuple(negative_index)
            log_base = graph.configuration.entries.colors.scale.log_base
            if arrange_by !== nothing
                entry_name = "graph.data.$(name).arrangement.arrange_by[$(row_index), $(column_index)]"
            elseif log_base === nothing
                entry_name = "graph.data.entries.matrix[$(row_index), $(column_index)]"
            else
                log_name = log_base === Log2Base ? "log2" : "log10"
                entry_name =
                    "$(log_name)(graph.data.entries.matrix[$(row_index), $(column_index)] +\n" *
                    "graph.configuration.entries.colors.scale.log_regularization)"
            end
            throw(ArgumentError(chomp("""
                                      too low $(entry_name): $(data[negative_index])
                                      is not at least: 0
                                      when using graph.configuration.$(name).order_source: SlantedPreSquaredOrder
                                      """)))
        end
    end

    return nothing
end

# The specified source of a side which copies from the other side, as `field: value` for error messages, if any. An
# inferred `SameOrder` or `SameTree` always comes with a specified one.
function same_source(side_configuration::HeatmapSideConfiguration)::Maybe{String}
    if side_configuration.order_source == SameOrder
        return "order_source: SameOrder"
    elseif side_configuration.tree_source == SameTree
        return "tree_source: SameTree"
    else
        return nothing
    end
end

# Validate the layout data and configuration of a side against its resolved sources, per the table in
# `HeatmapSideConfiguration`.
function validate_side_sources(
    name::AbstractString,
    side_data::HeatmapSideData,
    side_configuration::HeatmapSideConfiguration,
    sources::SideSources,
    other_name::AbstractString,
    other_sources::SideSources,
)::Nothing
    tree_source = sources.tree_source
    order_source = sources.order_source

    is_tree_built = tree_source in (ClusteredTree, OrderTree)
    for (field, value) in (("linkage", side_configuration.linkage), ("metric", side_configuration.metric))
        if value !== nothing && !is_tree_built
            throw(ArgumentError(chomp("""
                                      can't specify heatmap graph.configuration.$(name).$(field)
                                      without graph.configuration.$(name).tree_source: ClusteredTree or OrderTree
                                      """)))
        end
    end

    copy_source = same_source(side_configuration)
    if copy_source !== nothing && !side_configuration.include_hidden
        throw(ArgumentError(chomp("""
                                  can't specify heatmap graph.configuration.$(name).include_hidden
                                  for graph.configuration.$(name).$(copy_source)
                                  """)))
    end

    if tree_source == GivenTree
        if side_data.arrangement.hclust === nothing
            throw(ArgumentError(chomp("""
                                      must specify heatmap graph.data.$(name).arrangement.hclust
                                      for graph.configuration.$(name).tree_source: GivenTree
                                      """)))
        end
    elseif side_data.arrangement.hclust !== nothing
        throw(ArgumentError(chomp("""
                                  can't specify heatmap graph.data.$(name).arrangement.hclust
                                  for graph.configuration.$(name).tree_source: $(tree_source)
                                  """)))
    end

    if order_source == GivenOrder
        if side_data.entities.order === nothing && side_data.arrangement.order_by.vector === nothing
            throw(ArgumentError(chomp("""
                                      must specify heatmap graph.data.$(name).entities.order
                                      or graph.data.$(name).arrangement.order_by.vector
                                      for graph.configuration.$(name).order_source: GivenOrder
                                      """)))
        end
    elseif side_data.entities.order !== nothing
        throw(ArgumentError(chomp("""
                                  can't specify heatmap graph.data.$(name).entities.order
                                  for graph.configuration.$(name).order_source: $(order_source)
                                  """)))
    elseif side_data.arrangement.order_by.vector !== nothing
        throw(ArgumentError(chomp("""
                                  can't specify heatmap graph.data.$(name).arrangement.order_by.vector
                                  for graph.configuration.$(name).order_source: $(order_source)
                                  """)))
    end

    if order_source == GivenTreeOrder && !(tree_source in (GivenTree, SameTree))
        throw(ArgumentError(chomp("""
                                  can't specify heatmap graph.configuration.$(name).order_source: GivenTreeOrder
                                  for graph.configuration.$(name).tree_source: $(tree_source)
                                  """)))
    end

    if is_tree_reorder(order_source) && tree_source != ClusteredTree
        throw(ArgumentError(chomp("""
                                  can't specify heatmap graph.configuration.$(name).order_source: $(order_source)
                                  for graph.configuration.$(name).tree_source: $(tree_source)
                                  """)))
    end

    if tree_source == SameTree && other_sources.tree_source === nothing
        throw(ArgumentError(chomp("""
                                  can't specify heatmap graph.configuration.$(name).tree_source: SameTree
                                  without a tree for the $(other_name)
                                  """)))
    end

    if side_data.arrangement.arrange_by !== nothing && !is_tree_built && !is_slanted_order(order_source)
        throw(ArgumentError("no effect for specified graph.data.$(name).arrangement.arrange_by"))
    end

    is_clustered = tree_source == ClusteredTree
    ticks_source = side_configuration.ticks_source
    if !is_clustered &&
       side_configuration.groups_gap == 0 &&
       ticks_source == EntriesTicks &&
       side_data.arrangement.groups.vector !== nothing
        throw(ArgumentError("no effect for specified graph.data.$(name).arrangement.groups.vector"))
    end

    ## Unlike the groups, the subgroups have their own gap. They are of use if the side is clustered (they constrain the
    ## clustering), if they are gapped, or if the tick labels show them.
    if !is_clustered &&
       side_configuration.subgroups_gap == 0 &&
       ticks_source != SubgroupsTicks &&
       side_data.arrangement.subgroups.vector !== nothing
        throw(ArgumentError("no effect for specified graph.data.$(name).arrangement.subgroups.vector"))
    end

    if side_configuration.subgroups_gap > 0 && side_data.arrangement.subgroups.vector === nothing
        throw(ArgumentError(chomp("""
                                  can't specify heatmap graph.configuration.$(name).subgroups_gap
                                  without graph.data.$(name).arrangement.subgroups.vector
                                  """)))
    end

    if ticks_source == GroupsTicks && side_data.arrangement.groups.vector === nothing
        throw(ArgumentError(chomp("""
                                  can't specify heatmap graph.configuration.$(name).ticks_source: GroupsTicks
                                  without graph.data.$(name).arrangement.groups.vector
                                  """)))
    end

    if ticks_source == SubgroupsTicks && side_data.arrangement.subgroups.vector === nothing
        throw(ArgumentError(chomp("""
                                  can't specify heatmap graph.configuration.$(name).ticks_source: SubgroupsTicks
                                  without graph.data.$(name).arrangement.subgroups.vector
                                  """)))
    end

    return nothing
end

function Common.graph_to_figure(graph::HeatmapGraph; kind::FigureKind = PlainFigure)::PlotlyFigure
    validate(ValidationContext(["graph"]), graph)

    traces = Vector{GenericTrace}()

    next_colors_scale_index = [1]
    colors = configured_colors(;
        colors_configuration = graph.configuration.entries.colors,
        colors_title = prefer_data(graph.data.entries.title, graph.configuration.entries.colors.title),
        colors_values = entries_values(graph),
        next_colors_scale_index,
        mask = shown_cells_mask(graph),
    )

    placement = heatmap_placement(graph)

    # The order is that of the data; the `origin` decides which end of each axis the first entry is shown at.
    rows_mask = graph.data.rows.entities.mask
    columns_mask = graph.data.columns.entities.mask
    rows_order = displayed_order(
        placement.rows.order,
        rows_mask,
        graph.configuration.origin in (HeatmapTopLeft, HeatmapTopRight),
    )
    columns_order = displayed_order(
        placement.columns.order,
        columns_mask,
        graph.configuration.origin in (HeatmapBottomRight, HeatmapTopRight),
    )
    rows_ticks = side_ticks(graph.data.rows, graph.configuration.rows.ticks_source, rows_order)
    columns_ticks = side_ticks(graph.data.columns, graph.configuration.columns.ticks_source, columns_order)

    rows_annotations_data = side_annotations(graph.data.rows)
    columns_annotations_data = side_annotations(graph.data.columns)
    n_rows_annotations = length(rows_annotations_data)
    n_columns_annotations = length(columns_annotations_data)

    columns_sub_graph = SubGraph(;
        index = 1,
        n_graphs = 1,
        graphs_gap = nothing,
        n_annotations = n_rows_annotations,
        annotation_size = graph.configuration.rows.annotations,
        dendogram_size = graph.configuration.rows.dendogram_size,
    )

    rows_sub_graph = SubGraph(;
        index = 1,
        n_graphs = 1,
        graphs_gap = nothing,
        n_annotations = n_columns_annotations,
        annotation_size = graph.configuration.columns.annotations,
        dendogram_size = graph.configuration.columns.dendogram_size,
    )

    xaxis_index, _, yaxis_index, _ = plotly_sub_graph_axes(;
        basis_sub_graph = columns_sub_graph,
        values_sub_graph = rows_sub_graph,
        values_orientation = VerticalValues,
    )

    rows_gap_pixels_per_entry = entries_gap_pixels(
        rows_order,
        graph.data.rows.arrangement.groups.vector,
        graph.data.rows.arrangement.subgroups.vector,
        graph.configuration.rows,
    )
    columns_gap_pixels_per_entry = entries_gap_pixels(
        columns_order,
        graph.data.columns.arrangement.groups.vector,
        graph.data.columns.arrangement.subgroups.vector,
        graph.configuration.columns,
    )

    # The gaps before the entries of each side for a plot of a given size in pixels. The rows lie along the plot's
    # height, beside the annotations and the dendogram of the columns, and the columns along its width.
    function rows_gaps(plot_size::GenericSize{Float32})::Maybe{Vector{Float32}}
        return entries_gaps(
            rows_gap_pixels_per_entry;
            pixel_length = entries_pixel_length(;
                plot_pixel_length = plot_size.height,
                n_annotations = n_columns_annotations,
                annotation_size = graph.configuration.columns.annotations,
                dendogram_size = graph.configuration.columns.dendogram_size,
            ),
        )
    end
    function columns_gaps(plot_size::GenericSize{Float32})::Maybe{Vector{Float32}}
        return entries_gaps(
            columns_gap_pixels_per_entry;
            pixel_length = entries_pixel_length(;
                plot_pixel_length = plot_size.width,
                n_annotations = n_rows_annotations,
                annotation_size = graph.configuration.rows.annotations,
                dendogram_size = graph.configuration.rows.dendogram_size,
            ),
        )
    end

    # The traces are built once, with the gaps for the plot's size which the configured margins leave (but at least the
    # least plot's size). The layout finds the final size, and the positions for it then replace these in place (see
    # below). Which entries have gaps doesn't depend on the size, only how wide the gaps are.
    least_plot_size = least_plot_pixel_size(graph)
    configured_plot_size = configured_plot_pixel_size(graph.configuration.figure)
    traces_plot_size = GenericSize{Float32}(;
        width = max(configured_plot_size.width, least_plot_size.width),
        height = max(configured_plot_size.height, least_plot_size.height),
    )
    rows_gap_per_entry = rows_gaps(traces_plot_size)
    columns_gap_per_entry = columns_gaps(traces_plot_size)
    rows_position_per_entry = entries_centers(rows_gap_per_entry)
    columns_position_per_entry = entries_centers(columns_gap_per_entry)

    rows_padded_order = padded_order(rows_order, rows_gap_per_entry)
    columns_padded_order = padded_order(columns_order, columns_gap_per_entry)
    final_colors_values = colors.final_colors_values
    @assert final_colors_values isa AbstractMatrix
    # The gap cells are `missing`, which the trace's binary `z` holds as `NaN` (Plotly draws both as blank).
    expanded_z = padded_matrix(final_colors_values, rows_padded_order, columns_padded_order, missing)

    rows_hovers = entities_hovers(graph.data.rows.entities; names_title = graph.configuration.rows.title)
    columns_hovers = entities_hovers(graph.data.columns.entities; names_title = graph.configuration.columns.title)
    if kind === StaticFigure
        hovers = nothing
        scripted_hovers = nothing
    elseif kind === ScriptedFigure
        hovers = nothing
        scripted_hovers =
            heatmap_scripted_hovers(graph; rows_padded_order, columns_padded_order, rows_hovers, columns_hovers)
    else
        hovers = expand_hovers(;
            rows_padded_order,
            columns_padded_order,
            rows_hovers,
            columns_hovers,
            entries_hovers = hover_lines_texts(graph.data.cells.hover_lines),
        )
        if hovers !== nothing
            hovers = permutedims(hovers)
        end
        scripted_hovers = nothing
    end

    rows_boundaries = heatmap_boundaries(length(rows_order), rows_gap_per_entry)
    columns_boundaries = heatmap_boundaries(length(columns_order), columns_gap_per_entry)
    # The hover is the text alone, without Plotly's lines of the position and the value. A scripted figure has no text;
    # its fallback template shows the value until the script builds the text.
    if hovers !== nothing
        hovertemplate = "%{text}<extra></extra>"
    elseif scripted_hovers !== nothing
        hovertemplate = scripted_hovers.fallback_template
    else
        hovertemplate = nothing
    end
    heatmap_trace = Core.invokelatest(
        heatmap;
        name = "",
        x = columns_boundaries,
        y = rows_boundaries,
        z = expanded_z,
        xaxis = plotly_axis("x", xaxis_index; short = true),
        yaxis = plotly_axis("y", yaxis_index; short = true),
        text = hovers,
        hovertemplate,
        hoverinfo = hovertemplate === nothing ? "none" : nothing,
        # The gaps between the groups, and missing values, have no hover.
        hoverongaps = false,
        coloraxis = plotly_axis("color", 1),
        uid = trace_uid("Heatmap", nothing, nothing),
    )::GenericTrace{Dict{Symbol, Any}}
    # Set in the fields, since `heatmap` (and indexing the trace) would take the keys of a `Dict` as the path of a
    # nested attribute. The trace was made with the matrix, so it already holds the `transpose` a Julia matrix needs.
    heatmap_trace.fields[:z] = binary_matrix(expanded_z)
    if scripted_hovers !== nothing
        heatmap_trace.fields[:meta] = scripted_hovers.meta
    end
    push!(traces, heatmap_trace)

    has_legend_only_traces = [false]
    next_legend_index = [0]

    columns_annotations_colors = push_annotations_traces!(;
        traces,
        role = "Annotation of the columns",
        names = nothing,
        basis_sub_graph = columns_sub_graph,
        show_grid = true,
        values_orientation = VerticalValues,
        next_colors_scale_index,
        has_legend_only_traces,
        next_legend_index,
        annotations_data = columns_annotations_data,
        annotation_size = graph.configuration.columns.annotations,
        entries_hovers = entities_hovers(graph.data.columns.entities; names_title = graph.configuration.columns.title),
        mask = columns_mask,
        order = columns_order,
        position_per_entry = columns_position_per_entry,
    )

    rows_annotations_colors = push_annotations_traces!(;
        traces,
        role = "Annotation of the rows",
        names = nothing,
        basis_sub_graph = rows_sub_graph,
        show_grid = true,
        values_orientation = HorizontalValues,
        next_colors_scale_index,
        has_legend_only_traces,
        next_legend_index,
        annotations_data = rows_annotations_data,
        annotation_size = graph.configuration.rows.annotations,
        entries_hovers = entities_hovers(graph.data.rows.entities; names_title = graph.configuration.rows.title),
        mask = rows_mask,
        order = rows_order,
        position_per_entry = rows_position_per_entry,
    )

    rows_clusters = nothing
    rows_dendogram_values = nothing
    if graph.configuration.rows.dendogram_size > 0
        rows_hclust = placement.rows.hclust
        @assert rows_hclust !== nothing
        rows_clusters = displayed_hclust(rows_hclust, rows_mask)
        rows_max_height, rows_dendogram_values = push_dendogram_trace!(;
            traces,
            clusters = rows_clusters,
            values_orientation = HorizontalValues,
            dendogram_line = graph.configuration.rows.dendogram_line,
            position_per_entry = rows_position_per_entry,
            basis_sub_graph = rows_sub_graph,
            values_sub_graph = SubGraph(;
                index = 0,
                n_graphs = 1,
                graphs_gap = nothing,
                n_annotations = n_rows_annotations,
                annotation_size = graph.configuration.rows.annotations,
                dendogram_size = graph.configuration.rows.dendogram_size,
            ),
        )
    else
        rows_max_height = 0
    end

    columns_clusters = nothing
    columns_dendogram_values = nothing
    if graph.configuration.columns.dendogram_size > 0
        columns_hclust = placement.columns.hclust
        @assert columns_hclust !== nothing
        columns_clusters = displayed_hclust(columns_hclust, columns_mask)
        columns_max_height, columns_dendogram_values = push_dendogram_trace!(;
            traces,
            clusters = columns_clusters,
            values_orientation = VerticalValues,
            dendogram_line = graph.configuration.columns.dendogram_line,
            position_per_entry = columns_position_per_entry,
            basis_sub_graph = columns_sub_graph,
            values_sub_graph = SubGraph(;
                index = 0,
                n_graphs = 1,
                graphs_gap = nothing,
                n_annotations = n_columns_annotations,
                annotation_size = graph.configuration.columns.annotations,
                dendogram_size = graph.configuration.columns.dendogram_size,
            ),
        )
    else
        columns_max_height = 0
    end

    # Plotly draws an axis only where a trace uses it, so each axis of the names on a far side gets an empty trace.
    for (side_configuration, ticks, is_rows) in
        ((graph.configuration.rows, rows_ticks, true), (graph.configuration.columns, columns_ticks, false))
        if has_far_names(side_configuration, ticks)
            names_index, anchor_index = far_names_axes(;
                n_names_annotations = is_rows ? n_columns_annotations : n_rows_annotations,
                n_anchor_annotations = is_rows ? n_rows_annotations : n_columns_annotations,
                has_dendogram = side_configuration.dendogram_size > 0,
            )
            names_letter, anchor_letter = is_rows ? ("y", "x") : ("x", "y")
            push!(
                traces,
                Core.invokelatest(
                    scatter;
                    x = Float32[],
                    y = Float32[],
                    Symbol("$(names_letter)axis") => plotly_axis(names_letter, names_index; short = true, force = true),
                    Symbol("$(anchor_letter)axis") =>
                        plotly_axis(anchor_letter, anchor_index; short = true, force = true),
                    hoverinfo = "skip",
                    showlegend = false,
                    uid = trace_uid("Far names", is_rows ? "rows" : "columns", nothing),
                )::GenericTrace{Dict{Symbol, Any}},
            )
        end
    end

    # Each pass of the layout places the entries for its own size of the plot; the last pass is the final one.
    final_rows_gap_per_entry = Ref{Maybe{Vector{Float32}}}(nothing)
    final_columns_gap_per_entry = Ref{Maybe{Vector{Float32}}}(nothing)
    final_plot_size = Ref{Maybe{GenericSize{Float32}}}(nothing)
    final_pixel_patches = Ref{Maybe{PixelPatches}}(nothing)

    # Rebound, so the closure doesn't box them.
    layout = let rows_max_height = rows_max_height, columns_max_height = columns_max_height
        finalize_layout(graph) do graph, plot_size
            final_plot_size[] = plot_size
            final_pixel_patches[] = kind === ScriptedFigure ? PixelPatches() : nothing
            final_rows_gap_per_entry[] = rows_gaps(plot_size)
            final_columns_gap_per_entry[] = columns_gaps(plot_size)
            return heatmap_layout(;
                graph,
                colors,
                rows_order,
                columns_order,
                rows_ticks,
                columns_ticks,
                rows_gap_per_entry = final_rows_gap_per_entry[],
                columns_gap_per_entry = final_columns_gap_per_entry[],
                xaxis_index,
                yaxis_index,
                rows_annotations_data,
                columns_annotations_data,
                rows_annotations_colors,
                columns_annotations_colors,
                rows_max_height,
                columns_max_height,
                has_legend_only_traces,
                plot_size,
                pixel_patches = final_pixel_patches[],
            )
        end
    end

    # The traces hold these vectors, so updating them in place moves the traces to the positions of the final layout.
    for (position_per_entry, final_gap_per_entry, boundaries, clusters, dendogram_values) in (
        (rows_position_per_entry, final_rows_gap_per_entry[], rows_boundaries, rows_clusters, rows_dendogram_values),
        (
            columns_position_per_entry,
            final_columns_gap_per_entry[],
            columns_boundaries,
            columns_clusters,
            columns_dendogram_values,
        ),
    )
        if position_per_entry !== nothing
            @assert final_gap_per_entry !== nothing
            position_per_entry .= entries_centers(final_gap_per_entry)
            boundaries .= heatmap_boundaries(length(position_per_entry), final_gap_per_entry)
            if clusters !== nothing
                @assert dendogram_values !== nothing
                dendogram_values .= dendogram_coordinates(clusters, position_per_entry)[1]
            end
        end
    end

    # The script keeps the pixel sizes exact when the browser draws the plot at another size. The rows lie along the
    # plot's height, beside the annotations and the dendogram of the columns (which are along the height), and their
    # gaps span the annotations of the rows across the plot's width. The columns are the other way around.
    if kind === ScriptedFigure
        # The domains were recorded by the final pass of the layout.
        pixel_patches = final_pixel_patches[]
        @assert pixel_patches !== nothing
        add_pixel_scalar!(pixel_patches, "width"; axis = "x")
        add_pixel_scalar!(pixel_patches, "height"; axis = "y")
        plot_size = final_plot_size[]
        @assert plot_size !== nothing
        for (
            name,
            is_rows,
            axis_letter,
            axis_index,
            gap_pixels_per_entry,
            final_gap_per_entry,
            padded_order,
            position_per_entry,
            boundaries,
            clusters,
            dendogram_values,
            ticks,
            along_pixel_length,
            along_n_annotations,
            along_configuration,
            across_scalar,
            across_pixel_length,
            across_n_annotations,
            across_configuration,
        ) in (
            (
                "rows",
                true,
                "y",
                yaxis_index,
                rows_gap_pixels_per_entry,
                final_rows_gap_per_entry[],
                rows_padded_order,
                rows_position_per_entry,
                rows_boundaries,
                rows_clusters,
                rows_dendogram_values,
                rows_ticks,
                plot_size.height,
                n_columns_annotations,
                graph.configuration.columns,
                "width",
                plot_size.width,
                n_rows_annotations,
                graph.configuration.rows,
            ),
            (
                "columns",
                false,
                "x",
                xaxis_index,
                columns_gap_pixels_per_entry,
                final_columns_gap_per_entry[],
                columns_padded_order,
                columns_position_per_entry,
                columns_boundaries,
                columns_clusters,
                columns_dendogram_values,
                columns_ticks,
                plot_size.width,
                n_rows_annotations,
                graph.configuration.rows,
                "height",
                plot_size.height,
                n_columns_annotations,
                graph.configuration.columns,
            ),
        )
            if position_per_entry !== nothing
                @assert gap_pixels_per_entry !== nothing && final_gap_per_entry !== nothing
                part_base, part_rate = affine_coefficients(
                    pixel_length -> entries_pixel_length(;
                        plot_pixel_length = pixel_length,
                        n_annotations = along_n_annotations,
                        annotation_size = along_configuration.annotations,
                        dendogram_size = along_configuration.dendogram_size,
                    ),
                    along_pixel_length,
                    2 * along_pixel_length,
                )
                across_letter = is_rows ? "x" : "y"
                across_coefficients = affine_coefficients(
                    inverse_pixel_length -> begin
                        shape = gaps_shapes(;
                            gap_per_entry = final_gap_per_entry,
                            is_rows,
                            axis_index,
                            n_annotations = across_n_annotations,
                            annotation_size = across_configuration.annotations,
                            dendogram_size = across_configuration.dendogram_size,
                            pixel_length = 1 / inverse_pixel_length,
                            color = "",
                        )[1]
                        return Float64[shape["$(across_letter)0"]::Float64, shape["$(across_letter)1"]::Float64]
                    end,
                    1 / across_pixel_length,
                    1 / (2 * across_pixel_length),
                )
                # The side's own configuration is the `across_configuration` (its annotations lie across the plot).
                far_axis_index = if has_far_names(across_configuration, ticks)
                    far_names_axes(;
                        n_names_annotations = along_n_annotations,
                        n_anchor_annotations = across_n_annotations,
                        has_dendogram = across_configuration.dendogram_size > 0,
                    )[1]
                else
                    nothing
                end
                add_heatmap_side_pixel_patches!(
                    pixel_patches;
                    traces,
                    layout,
                    name,
                    axis_letter,
                    axis_index,
                    far_axis_index,
                    ticks,
                    side_configuration = across_configuration,
                    gap_pixels_per_entry,
                    padded_order,
                    position_per_entry,
                    boundaries,
                    clusters,
                    dendogram_values,
                    part = [part_rate, part_base],
                    across_scalar,
                    across_coefficients,
                )
            end
        end
        set_layout_pixel_patches!(layout, pixel_patches)
    end
    set_layout_ui_revision!(layout, graph, kind)

    return plotly_figure(traces, layout)
end

# The `entries` (tick labels or their positions, in the shown order) on the main axis of a side with a
# `side_configuration`: all of them, or with `alternate_names` the 1st, 3rd, ... (the rest are on the far side).
function main_names_entries(side_configuration::HeatmapSideConfiguration, entries::AbstractVector)::AbstractVector
    return side_configuration.alternate_names ? entries[1:2:end] : entries
end

# The `entries` (tick labels or their positions, in the shown order) on the far axis of a side with `alternate_names`:
# the 2nd, 4th, ...
function far_names_entries(entries::AbstractVector)::AbstractVector
    return entries[2:2:end]
end

# The `n_labels` tick labels of a side of a heatmap, in the shown order. Each label is of a run of the shown entries,
# given as the range of their (1-based) positions in the shown order. The `runs` are `nothing` for the names of the
# entries, where each label is of its own entry. The names are kept as given rather than copied. Copying iterates them,
# and a session compiles that for a type our cache doesn't know (e.g. the strings of a Python list).
struct SideTicks
    labels::AbstractVector{<:AbstractString}
    n_labels::Int
    runs::Maybe{Vector{UnitRange{Int}}}
end

# The tick labels of a side of a heatmap by its `ticks_source` (see `TicksSource`), given the `side_data` and the
# `order` of the shown entries. This is `nothing` if the side shows the names of its entries and they have none.
function side_ticks(
    side_data::HeatmapSideData,
    ticks_source::TicksSource,
    order::AbstractVector{<:Integer},
)::Maybe{SideTicks}
    if ticks_source == EntriesTicks
        names = side_data.entities.names
        if names === nothing
            return nothing
        end
        return SideTicks(masked_values(names, nothing, order), length(order), nothing)
    end

    groups = side_data.arrangement.groups.vector
    @assert groups !== nothing
    if ticks_source == GroupsTicks
        return runs_ticks(groups, nothing, order)
    end
    subgroups = side_data.arrangement.subgroups.vector
    @assert subgroups !== nothing
    return runs_ticks(groups, subgroups, order)
end

# The tick labels of the runs of the `groups`, or of the `subgroups` if they are given, along the `order` of the shown
# entries. A run of a subgroup also ends where the run of its group ends.
function runs_ticks(
    groups::AbstractVector,
    subgroups::Maybe{AbstractVector},
    order::AbstractVector{<:Integer},
)::SideTicks
    labelled = subgroups === nothing ? groups : subgroups
    labels = String[]
    runs = UnitRange{Int}[]
    for (position, entry_index) in enumerate(order)
        if position > 1 &&
           groups[entry_index] == groups[order[position - 1]] &&
           (subgroups === nothing || subgroups[entry_index] == subgroups[order[position - 1]])
            runs[end] = first(runs[end]):position
        else
            push!(labels, group_label(labelled[entry_index]))
            push!(runs, position:position)
        end
    end
    return SideTicks(labels, length(labels), runs)
end

# The tick label of a group (or a subgroup): its name, or its number (without a decimal point if it is whole).
function group_label(group::AbstractString)::String
    return String(group)
end

function group_label(group::Real)::String
    return isinteger(group) ? string(Int(group)) : string(group)
end

# The position of each of the `ticks` along the axis of its side, given the `positions` of the shown entries. A label
# of a run is in the middle of the positions of its first and last entries.
function ticks_positions(ticks::SideTicks, positions::AbstractVector{<:Real})::AbstractVector{<:Real}
    runs = ticks.runs
    if runs === nothing
        return positions
    end
    return Float32[(positions[first(run)] + positions[last(run)]) / 2 for run in runs]
end

# Whether a side of a heatmap with a `side_configuration` and `ticks` has an axis of names on its far side. This needs
# `alternate_names`, and more than one tick label. Plotly would give a far axis without labels ticks of its own.
function has_far_names(side_configuration::HeatmapSideConfiguration, ticks::Maybe{SideTicks})::Bool
    return side_configuration.alternate_names && ticks !== nothing && ticks.n_labels > 1
end

# The indices of the axes of the names on the far side of a side of a heatmap. The names are on an axis of their side's
# direction, after the `n_names_annotations` annotations of that direction, the heatmap's axis and the other side's
# dendogram. It is anchored to an axis of the other direction: the side's own dendogram, if it `has_dendogram`, else the
# heatmap's, after the `n_anchor_annotations` annotations of that direction.
function far_names_axes(;
    n_names_annotations::Integer,
    n_anchor_annotations::Integer,
    has_dendogram::Bool,
)::Tuple{Int, Int}
    return (n_names_annotations + 3, n_anchor_annotations + (has_dendogram ? 2 : 1))
end

# Add to the `layout` the axis of the `letter` and `index` holding the names on the far side of a side of a heatmap: the
# 2nd, 4th, ... of the `names` (in the shown order) at their `positions`. It overlays the side's main axis (of the
# `main_index`) on its `sub_graph`, follows its `range`, and is anchored to the axis of the other direction of the
# `anchor_index`, so the names are beyond it.
function set_layout_far_names_axis!(
    layout::Layout;
    letter::AbstractString,
    index::Integer,
    main_index::Integer,
    anchor_index::Integer,
    names::AbstractVector{<:AbstractString},
    positions::AbstractVector{<:Real},
    ticks_angle::Maybe{Real},
    ticks_font::FontConfiguration,
    range::Range,
    sub_graph::SubGraph,
    sides_content::SidesContent,
    pixel_patches::Maybe{PixelPatches},
)::Nothing
    axis = plotly_axis(letter, index)
    @assert axis !== nothing
    set_layout_axis!(
        layout,
        axis,
        AxisConfiguration(; show_grid = false, ticks_angle, ticks_font);
        sides_content,
        ticks_values = far_names_entries(positions),
        ticks_labels = far_names_entries(names),
        range,
        domain = plotly_sub_graph_domain(sub_graph),
        is_far_side = true,
    )
    add_sub_graph_domain_pixel_patch!(pixel_patches; axis, sub_graph)
    main_axis = plotly_axis(letter, main_index; short = true, force = true)
    layout[axis][:overlaying] = main_axis
    layout[axis][:matches] = main_axis
    layout[axis][:anchor] = plotly_axis(letter == "x" ? "y" : "x", anchor_index; short = true, force = true)
    return nothing
end

function heatmap_layout(;
    graph::HeatmapGraph,
    colors::ConfiguredColors,
    rows_order::AbstractVector{<:Integer},
    columns_order::AbstractVector{<:Integer},
    rows_ticks::Maybe{SideTicks},
    columns_ticks::Maybe{SideTicks},
    rows_gap_per_entry::Maybe{AbstractVector{<:Real}},
    columns_gap_per_entry::Maybe{AbstractVector{<:Real}},
    xaxis_index::Maybe{Integer},
    yaxis_index::Maybe{Integer},
    rows_annotations_data::AbstractVector{AnnotationData},
    columns_annotations_data::AbstractVector{AnnotationData},
    rows_annotations_colors::AbstractVector{ConfiguredColors},
    columns_annotations_colors::AbstractVector{ConfiguredColors},
    rows_max_height::Real,
    columns_max_height::Real,
    has_legend_only_traces::AbstractVector{Bool},
    plot_size::GenericSize{Float32},
    pixel_patches::Maybe{PixelPatches} = nothing,
)::Layout
    n_rows_annotations = length(rows_annotations_data)
    n_columns_annotations = length(columns_annotations_data)

    # The side panel holds one legend per categorical annotation (columns then rows, in the order their traces were
    # pushed), then the color scales.
    figure_configuration = graph.configuration.figure
    legends = Tuple{Maybe{AbstractString}, Vector{String}, LegendConfiguration}[]
    for (annotations_colors, annotations_data) in
        ((columns_annotations_colors, columns_annotations_data), (rows_annotations_colors, rows_annotations_data))
        for (annotation_colors, annotation_data) in zip(annotations_colors, annotations_data)
            if annotation_colors.show_in_legend && annotation_colors.final_categorical_palette !== nothing
                push!(
                    legends,
                    (
                        prefer_data(annotation_data.values.title, annotation_data.colors.title),
                        annotation_colors.legend_labels,
                        annotation_data.colors.legend,
                    ),
                )
            end
        end
    end
    has_hovers =
        !isempty(graph.data.cells.hover_lines) ||
        entities_hovers(graph.data.rows.entities) !== nothing ||
        entities_hovers(graph.data.columns.entities) !== nothing

    sides_content = SidesContent(graph; plot_size)
    layout = plotly_layout(
        figure_configuration;
        sides_content,
        title = graph.data.figure_title,
        has_legend = !isempty(legends),
        has_hovers,
    )

    rows_position_per_entry = entries_centers(rows_gap_per_entry)
    rows_positions = rows_position_per_entry === nothing ? collect(1:length(rows_order)) : rows_position_per_entry
    rows_ticks_positions = rows_ticks === nothing ? nothing : ticks_positions(rows_ticks, rows_positions)
    rows_axis_sub_graph = SubGraph(;
        index = 1,
        n_graphs = 1,
        graphs_gap = nothing,
        n_annotations = n_columns_annotations,
        annotation_size = graph.configuration.columns.annotations,
        dendogram_size = graph.configuration.columns.dendogram_size,
        pixel_length = plot_size.height,
    )
    set_layout_axis!(
        layout,
        plotly_axis("y", yaxis_index),
        AxisConfiguration(;
            show_grid = false,
            show_ticks = rows_ticks !== nothing && graph.configuration.rows.show_ticks,
            ticks_angle = graph.configuration.rows.ticks_angle,
            ticks_font = graph.configuration.rows.ticks_font,
            title_font = graph.configuration.rows.title_font,
        );
        sides_content,
        title = graph.configuration.rows.title,
        ticks_values = if rows_ticks_positions === nothing
            nothing
        else
            main_names_entries(graph.configuration.rows, rows_ticks_positions)
        end,
        ticks_labels = if rows_ticks === nothing
            nothing
        else
            main_names_entries(graph.configuration.rows, rows_ticks.labels)
        end,
        range = Range(; minimum = 0.5, maximum = last(rows_positions) + 0.5),
        domain = plotly_sub_graph_domain(rows_axis_sub_graph),
    )
    add_sub_graph_domain_pixel_patch!(
        pixel_patches;
        axis = plotly_axis("y", yaxis_index),
        sub_graph = rows_axis_sub_graph,
    )
    if has_far_names(graph.configuration.rows, rows_ticks)
        @assert rows_ticks !== nothing && rows_ticks_positions !== nothing
        names_index, anchor_index = far_names_axes(;
            n_names_annotations = n_columns_annotations,
            n_anchor_annotations = n_rows_annotations,
            has_dendogram = graph.configuration.rows.dendogram_size > 0,
        )
        set_layout_far_names_axis!(
            layout;
            letter = "y",
            index = names_index,
            main_index = n_columns_annotations + 1,
            anchor_index,
            names = rows_ticks.labels,
            positions = rows_ticks_positions,
            ticks_angle = graph.configuration.rows.ticks_angle,
            ticks_font = graph.configuration.rows.ticks_font,
            range = Range(; minimum = 0.5, maximum = last(rows_positions) + 0.5),
            sub_graph = rows_axis_sub_graph,
            sides_content,
            pixel_patches,
        )
    end

    columns_position_per_entry = entries_centers(columns_gap_per_entry)
    columns_positions =
        columns_position_per_entry === nothing ? collect(1:length(columns_order)) : columns_position_per_entry
    columns_ticks_positions = columns_ticks === nothing ? nothing : ticks_positions(columns_ticks, columns_positions)
    columns_axis_sub_graph = SubGraph(;
        index = 1,
        n_graphs = 1,
        graphs_gap = nothing,
        n_annotations = n_rows_annotations,
        annotation_size = graph.configuration.rows.annotations,
        dendogram_size = graph.configuration.rows.dendogram_size,
        pixel_length = plot_size.width,
    )
    set_layout_axis!(
        layout,
        plotly_axis("x", xaxis_index),
        AxisConfiguration(;
            show_grid = false,
            show_ticks = columns_ticks !== nothing && graph.configuration.columns.show_ticks,
            ticks_angle = graph.configuration.columns.ticks_angle,
            ticks_font = graph.configuration.columns.ticks_font,
            title_font = graph.configuration.columns.title_font,
        );
        sides_content,
        title = graph.configuration.columns.title,
        ticks_values = if columns_ticks_positions === nothing
            nothing
        else
            main_names_entries(graph.configuration.columns, columns_ticks_positions)
        end,
        ticks_labels = if columns_ticks === nothing
            nothing
        else
            main_names_entries(graph.configuration.columns, columns_ticks.labels)
        end,
        range = Range(; minimum = 0.5, maximum = last(columns_positions) + 0.5),
        domain = plotly_sub_graph_domain(columns_axis_sub_graph),
    )
    add_sub_graph_domain_pixel_patch!(
        pixel_patches;
        axis = plotly_axis("x", xaxis_index),
        sub_graph = columns_axis_sub_graph,
    )
    # The columns' annotations are stacked vertically, so their names are anchored beyond the last one.
    columns_names_anchor =
        annotations_names_anchor(; axis_letter = "y", n_annotations = n_columns_annotations, is_vertical = true)
    if columns_names_anchor !== nothing
        columns_names_axis = plotly_axis("x", xaxis_index)
        @assert columns_names_axis !== nothing
        layout[columns_names_axis][:anchor] = columns_names_anchor
    end
    if has_far_names(graph.configuration.columns, columns_ticks)
        @assert columns_ticks !== nothing && columns_ticks_positions !== nothing
        names_index, anchor_index = far_names_axes(;
            n_names_annotations = n_rows_annotations,
            n_anchor_annotations = n_columns_annotations,
            has_dendogram = graph.configuration.columns.dendogram_size > 0,
        )
        set_layout_far_names_axis!(
            layout;
            letter = "x",
            index = names_index,
            main_index = n_rows_annotations + 1,
            anchor_index,
            names = columns_ticks.labels,
            positions = columns_ticks_positions,
            ticks_angle = graph.configuration.columns.ticks_angle,
            ticks_font = graph.configuration.columns.ticks_font,
            range = Range(; minimum = 0.5, maximum = last(columns_positions) + 0.5),
            sub_graph = columns_axis_sub_graph,
            sides_content,
            pixel_patches,
        )
    end

    # The gaps between columns run across the plot's height, through the columns' annotations. The gaps between rows run
    # across its width.
    gaps = vcat(
        gaps_shapes(;
            gap_per_entry = columns_gap_per_entry,
            is_rows = false,
            axis_index = xaxis_index,
            n_annotations = n_columns_annotations,
            annotation_size = graph.configuration.columns.annotations,
            dendogram_size = graph.configuration.columns.dendogram_size,
            pixel_length = plot_size.height,
            color = figure_configuration.background_color,
        ),
        gaps_shapes(;
            gap_per_entry = rows_gap_per_entry,
            is_rows = true,
            axis_index = yaxis_index,
            n_annotations = n_rows_annotations,
            annotation_size = graph.configuration.rows.annotations,
            dendogram_size = graph.configuration.rows.dendogram_size,
            pixel_length = plot_size.width,
            color = figure_configuration.background_color,
        ),
    )
    if !isempty(gaps)
        layout["shapes"] = gaps
    end

    layout["annotations"] = plotly_annotations = []
    for (
        axis_letter,
        values_orientation,
        annotations_data,
        annotations_colors,
        annotation_size,
        dendogram_size,
        max_height,
        ticks_angle,
        annotations_font,
        pixel_length,
    ) in (
        (
            "y",
            VerticalValues,
            columns_annotations_data,
            columns_annotations_colors,
            graph.configuration.columns.annotations,
            graph.configuration.columns.dendogram_size,
            columns_max_height,
            graph.configuration.rows.ticks_angle,
            graph.configuration.columns.annotations_font,
            plot_size.height,
        ),
        (
            "x",
            HorizontalValues,
            rows_annotations_data,
            rows_annotations_colors,
            graph.configuration.rows.annotations,
            graph.configuration.rows.dendogram_size,
            rows_max_height,
            graph.configuration.columns.ticks_angle,
            graph.configuration.rows.annotations_font,
            plot_size.width,
        ),
    )
        n_annotations = 0
        if annotations_colors !== nothing
            n_annotations = length(annotations_colors)
            for annotation_index in 1:n_annotations
                annotation_data = annotations_data[annotation_index]
                sub_graph = SubGraph(;
                    index = -annotation_index,
                    n_graphs = 1,
                    graphs_gap = nothing,
                    n_annotations,
                    annotation_size,
                    is_vertical = values_orientation == VerticalValues,
                    dendogram_size,
                    pixel_length,
                )
                push_plotly_annotation!(;
                    plotly_annotations,
                    values_sub_graph = sub_graph,
                    values_orientation,
                    title = prefer_data(annotation_data.values.title, annotation_data.colors.title),
                    ticks_angle,
                    font = annotations_font,
                    sides_content,
                )
                set_layout_axis!(
                    layout,
                    plotly_axis(axis_letter, annotation_index),
                    AxisConfiguration(; show_grid = false, show_ticks = false);
                    sides_content,
                    range = Range(; minimum = 0, maximum = 1),
                    domain = plotly_sub_graph_domain(sub_graph),
                    is_tick_axis = false,
                    is_fixed_range = true,
                )
                add_sub_graph_domain_pixel_patch!(
                    pixel_patches;
                    axis = plotly_axis(axis_letter, annotation_index),
                    sub_graph,
                )
            end
        end

        if dendogram_size > 0
            dendogram_sub_graph = SubGraph(;
                index = 0,
                n_graphs = 1,
                graphs_gap = nothing,
                n_annotations,
                annotation_size,
                dendogram_size,
                pixel_length,
            )
            set_layout_axis!(
                layout,
                plotly_axis(axis_letter, n_annotations + 1 + 1),
                AxisConfiguration(; show_grid = false, show_ticks = false);
                sides_content,
                title = nothing,
                range = Range(0, max_height),
                domain = plotly_sub_graph_domain(dendogram_sub_graph),
                is_tick_axis = false,
                is_fixed_range = true,
            )
            add_sub_graph_domain_pixel_patch!(
                pixel_patches;
                axis = plotly_axis(axis_letter, n_annotations + 1 + 1),
                sub_graph = dendogram_sub_graph,
            )
        end
    end

    side_panel_items = SidePanelItem[]
    for (legend_index, (legend_title, legend_labels, legend_configuration)) in enumerate(legends)
        # An annotation is a row or a column of colors, so its legend entries are symbols.
        set_layout_legend!(layout, legend_index; title = legend_title, is_data_legend = false)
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

    for (annotations_colors, annotations_data) in
        ((columns_annotations_colors, columns_annotations_data), (rows_annotations_colors, rows_annotations_data))
        if annotations_colors !== nothing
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
        end
    end

    if has_legend_only_traces[1]
        layout["xaxis99"] =
            Dict(:domain => [0, 0.001], :showgrid => false, :showticklabels => false, :fixedrange => true)
        layout["yaxis99"] =
            Dict(:domain => [0, 0.001], :showgrid => false, :showticklabels => false, :fixedrange => true)
    end

    if n_rows_annotations > 0 || n_columns_annotations > 0
        layout["bargap"] = 0
    end

    place_side_panel!(layout, figure_configuration, side_panel_items; sides_content, pixel_patches)
    set_layout_margins!(layout, figure_configuration, sides_content)

    return layout
end

# Whether the clustering of a side leaves out its hidden entries. A given tree covers all of them, so it is used as is.
function is_clustering_shown(side_data::HeatmapSideData, side_configuration::HeatmapSideConfiguration)::Bool
    return !side_configuration.include_hidden &&
           side_data.entities.mask !== nothing &&
           side_data.arrangement.hclust === nothing
end

# The masks which cut the rows and the columns (see `HeatmapSideConfiguration`), or `nothing` for a side which isn't
# cut. A side copying the order or tree of the other one is cut (and completed) exactly as the side it copies from; its
# own mask only matters when it is displayed.
function placement_masks(
    graph::HeatmapGraph,
)::Tuple{Maybe{Union{AbstractVector{Bool}, BitVector}}, Maybe{Union{AbstractVector{Bool}, BitVector}}}
    rows_mask = is_clustering_shown(graph.data.rows, graph.configuration.rows) ? graph.data.rows.entities.mask : nothing
    columns_mask = if is_clustering_shown(graph.data.columns, graph.configuration.columns)
        graph.data.columns.entities.mask
    else
        nothing
    end

    if same_source(graph.configuration.rows) !== nothing
        rows_mask = columns_mask
    elseif same_source(graph.configuration.columns) !== nothing
        columns_mask = rows_mask
    end

    return (rows_mask, columns_mask)
end

# The data of a side restricted to its shown entries, for clustering them alone: the shown entries of the given order
# (by the `order` or the `order_by`), the groups and subgroups, and the matching dimension of the `arrange_by` matrix.
# Nothing else takes part in the clustering.
function shown_side_data(
    side::HeatmapSideData,
    mask::Union{AbstractVector{Bool}, BitVector},
    dimension::Integer,
)::HeatmapSideData
    order = given_entities_order(side)
    if order !== nothing
        shown_positions = cumsum(mask)
        order = Int32[shown_positions[index] for index in order if mask[index]]
    end

    arrange_by = side.arrangement.arrange_by
    if arrange_by !== nothing
        arrange_by = dimension == 1 ? arrange_by[mask, :] : arrange_by[:, mask]
    end

    return HeatmapSideData(;
        entities = VectorEntitiesData(; order),
        arrangement = ArrangementData(;
            groups = VectorValuesData(; vector = masked_values(side.arrangement.groups.vector, mask, nothing)),
            subgroups = VectorValuesData(; vector = masked_values(side.arrangement.subgroups.vector, mask, nothing)),
            arrange_by,
        ),
    )
end

# The order of a side clustered without its hidden entries, extended to all the entries: the shown ones in their order,
# then the hidden ones.
function all_entries_order(
    order::AbstractVector{<:Integer},
    mask::Union{AbstractVector{Bool}, BitVector},
)::AbstractVector{<:Integer}
    return vcat(findall(mask)[order], findall(map(!, mask)))
end

# The tree of a side clustered without its hidden entries, extended to all the entries: the leaves renumbered back to
# the entries they stand for, and each hidden entry joined to the root at the height of the tree, so the order of the
# tree is the order above.
function all_entries_hclust(clusters::Hclust, mask::Union{AbstractVector{Bool}, BitVector})::Hclust
    shown_indices = findall(mask)

    merges = copy(clusters.merges)
    is_leaf = merges .< 0
    merges[is_leaf] .= .-shown_indices[.-merges[is_leaf]]

    heights = copy(clusters.heights)
    top_height = isempty(heights) ? zero(eltype(heights)) : maximum(heights)
    root = isempty(heights) ? -shown_indices[1] : length(heights)
    for hidden_index in findall(map(!, mask))
        merges = vcat(merges, [root -hidden_index])
        push!(heights, top_height)
        root = length(heights)
    end

    return Hclust(merges, heights, all_entries_order(clusters.order, mask), clusters.linkage)
end

# The placement of the shown entries of a side, from its placement of all of them: the inverse of `all_entries_order`
# and `all_entries_hclust`. Without a `placement` there is none, and without a `mask` it is the same.
function shown_side_placement(
    placement::Maybe{SidePlacement},
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}},
)::Maybe{SidePlacement}
    if placement === nothing || mask === nothing
        return placement
    end

    shown_position_per_entry = cumsum(mask)
    order = Int[shown_position_per_entry[entry] for entry in placement.order if mask[entry]]  # `Hclust` takes `Int`.
    clusters = placement.hclust
    if clusters !== nothing
        n_merges = length(order) - 1
        merges = clusters.merges[1:n_merges, :]
        is_leaf = merges .< 0
        merges[is_leaf] .= .-shown_position_per_entry[.-merges[is_leaf]]
        clusters = Hclust(merges, clusters.heights[1:n_merges], order, clusters.linkage)
    end
    return SidePlacement(order, clusters)
end

# The placement of the rows and the columns of a graph. A side with a `reused` placement keeps it (see
# `reuse_placement!`).
function compute_heatmap_placement(
    graph::HeatmapGraph;
    reused_rows::Maybe{SidePlacement} = nothing,
    reused_columns::Maybe{SidePlacement} = nothing,
)::HeatmapGraphPlacement
    rows_mask, columns_mask = placement_masks(graph)
    if rows_mask === nothing && columns_mask === nothing
        return compute_clustered_placement(graph; reused_rows, reused_columns)
    end

    values = entries_values(graph)
    clustered_graph = HeatmapGraph(
        HeatmapGraphData(;
            entries = MatrixValuesData(
                values[rows_mask === nothing ? (:) : rows_mask, columns_mask === nothing ? (:) : columns_mask],
            ),
            rows = rows_mask === nothing ? graph.data.rows : shown_side_data(graph.data.rows, rows_mask, 1),
            columns = if columns_mask === nothing
                graph.data.columns
            else
                shown_side_data(graph.data.columns, columns_mask, 2)
            end,
        ),
        shown_entries_configuration(graph),
    )
    clustered_placement = compute_clustered_placement(
        clustered_graph;
        reused_rows = shown_side_placement(reused_rows, rows_mask),
        reused_columns = shown_side_placement(reused_columns, columns_mask),
    )
    rows_sources = side_sources(graph.data.rows, graph.configuration.rows)
    columns_sources = side_sources(graph.data.columns, graph.configuration.columns)

    rows_order = clustered_placement.rows.order
    rows_hclust = clustered_placement.rows.hclust
    if rows_mask !== nothing
        rows_order = all_entries_side_order(graph.data.rows, rows_sources, rows_order, rows_hclust, rows_mask)
        rows_hclust = rows_hclust === nothing ? nothing : all_entries_hclust(rows_hclust, rows_mask)
    end

    columns_order = clustered_placement.columns.order
    columns_hclust = clustered_placement.columns.hclust
    if columns_mask !== nothing
        columns_order =
            all_entries_side_order(graph.data.columns, columns_sources, columns_order, columns_hclust, columns_mask)
        columns_hclust = columns_hclust === nothing ? nothing : all_entries_hclust(columns_hclust, columns_mask)
    end

    # A reused side keeps its placement as is.
    if reused_rows !== nothing
        rows_order, rows_hclust = reused_rows.order, reused_rows.hclust
    end
    if reused_columns !== nothing
        columns_order, columns_hclust = reused_columns.order, reused_columns.hclust
    end

    if rows_sources.order_source == SameOrder
        rows_order, rows_hclust = copied_order_side_placement(graph.data.rows, rows_order, rows_hclust, columns_order)
    elseif columns_sources.order_source == SameOrder
        columns_order, columns_hclust =
            copied_order_side_placement(graph.data.columns, columns_order, columns_hclust, rows_order)
    end

    return HeatmapGraphPlacement(SidePlacement(rows_order, rows_hclust), SidePlacement(columns_order, columns_hclust))
end

# The configuration for placing the shown entries of a graph. A side copying the order of the other one by its own
# given tree is cut as the side it copies, but its tree isn't, so it is placed here without a tree (see
# `copied_order_side_placement`).
function shown_entries_configuration(graph::HeatmapGraph)::HeatmapGraphConfiguration
    configuration = graph.configuration
    if is_order_copied_by_given_tree(graph.data.rows, configuration.rows)
        configuration = with_field(configuration, :rows, treeless_side_configuration(configuration.rows))
    elseif is_order_copied_by_given_tree(graph.data.columns, configuration.columns)
        configuration = with_field(configuration, :columns, treeless_side_configuration(configuration.columns))
    end
    return configuration
end

# Whether a side copies the order of the other one by its own given tree.
function is_order_copied_by_given_tree(side_data::HeatmapSideData, side_configuration::HeatmapSideConfiguration)::Bool
    return side_data.arrangement.hclust !== nothing && side_configuration.order_source == SameOrder
end

# The configuration of a side which needs no tree.
function treeless_side_configuration(side_configuration::HeatmapSideConfiguration)::HeatmapSideConfiguration
    return with_field(with_field(side_configuration, :tree_source, nothing), :dendogram_size, 0)
end

# The placement of a side copying the order of the other one, once the other side is placed with all its entries. A
# side without a tree copies all of that order. A side with its own given tree reorders that tree by it.
function copied_order_side_placement(
    side_data::HeatmapSideData,
    order::AbstractVector{<:Integer},
    clusters::Maybe{Hclust},
    other_order::AbstractVector{<:Integer},
)::Tuple{AbstractVector{<:Integer}, Maybe{Hclust}}
    given_clusters = side_data.arrangement.hclust
    if given_clusters !== nothing
        reordered_clusters = reorder_hclust(given_clusters; order = other_order)
        return (reordered_clusters.order, reordered_clusters)
    elseif clusters === nothing
        return (other_order, nothing)
    else
        return (order, clusters)
    end
end

# The order of all the entries of a side placed without its hidden entries. An order without a tree which isn't
# computed (given, or of the entries as they are) is kept whole, so hiding entries doesn't move the others. Any other
# order is extended to all the entries, with the hidden ones last.
function all_entries_side_order(
    side_data::HeatmapSideData,
    sources::SideSources,
    order::AbstractVector{<:Integer},
    clusters::Maybe{Hclust},
    mask::Union{AbstractVector{Bool}, BitVector},
)::AbstractVector{<:Integer}
    if clusters === nothing
        if sources.order_source == GivenOrder
            given_order = given_entities_order(side_data)
            @assert given_order !== nothing
            return given_order
        elseif sources.order_source == EntryOrder
            return collect(1:length(mask))
        end
    end
    return all_entries_order(order, mask)
end

# The placement of the entries of a graph, clustering all of them. A side with a `reused` placement isn't computed, and
# the other side uses its placement as if it were computed (see `reuse_placement!`).
function compute_clustered_placement(
    graph::HeatmapGraph;
    reused_rows::Maybe{SidePlacement} = nothing,
    reused_columns::Maybe{SidePlacement} = nothing,
)::HeatmapGraphPlacement
    values = arranging_values(graph)
    data_rows_arrange_by = prefer_data(graph.data.rows.arrangement.arrange_by, values)
    data_columns_arrange_by = prefer_data(graph.data.columns.arrangement.arrange_by, values)
    @assert data_rows_arrange_by !== nothing
    @assert data_columns_arrange_by !== nothing

    rows_sources = side_sources(graph.data.rows, graph.configuration.rows)
    columns_sources = side_sources(graph.data.columns, graph.configuration.columns)

    slant_rows = is_slanted_order(rows_sources.order_source)
    slant_columns = is_slanted_order(columns_sources.order_source)

    slant_rows_is_pre_squared = rows_sources.order_source == SlantedPreSquaredOrder
    slant_columns_is_pre_squared = columns_sources.order_source == SlantedPreSquaredOrder

    is_rows_slant_following =
        is_entries_slant_following(graph.data.rows, rows_sources, graph.data.columns, columns_sources)
    is_columns_slant_following =
        is_entries_slant_following(graph.data.columns, columns_sources, graph.data.rows, rows_sources)

    if slant_rows &&
       slant_columns &&
       slant_rows_is_pre_squared == slant_columns_is_pre_squared &&
       data_rows_arrange_by === data_columns_arrange_by
        slant_rows_order, slant_columns_order =
            slanted_orders(data_rows_arrange_by; squared_order = !slant_rows_is_pre_squared)
    else
        slant_rows_order = nothing
        slant_columns_order = nothing

        if slant_rows && reused_rows === nothing
            if columns_sources.order_source == SameOrder
                slant_rows_order, slant_columns_order =
                    slanted_orders(data_rows_arrange_by; same_order = true, squared_order = !slant_rows_is_pre_squared)
            elseif !is_rows_slant_following
                slant_rows_order, _ =
                    slanted_orders(data_rows_arrange_by; order_cols = false, squared_order = !slant_rows_is_pre_squared)
            end
        end

        if slant_columns && reused_columns === nothing
            if rows_sources.order_source == SameOrder
                slant_rows_order, slant_columns_order = slanted_orders(
                    data_columns_arrange_by;
                    same_order = true,
                    squared_order = !slant_columns_is_pre_squared,
                )
            elseif !is_columns_slant_following
                _, slant_columns_order = slanted_orders(
                    data_columns_arrange_by;
                    order_rows = false,
                    squared_order = !slant_columns_is_pre_squared,
                )
            end
        end
    end

    # The rows `arrange_by` is transposed so that, as for the columns, the distances are between its columns.
    data_rows_arrange_by = PermutedDimsArray(data_rows_arrange_by, (2, 1))

    # A side whose slant follows the other side is slanted against the final order of the other side, so it is
    # finalized after it. A side copying from the other one is also finalized after it.
    if is_rows_slant_following
        unordered_rows_hclust = nothing
        if columns_sources.tree_source == SameTree
            unordered_rows_hclust =
                unordered_hclust(graph.data.rows, graph.configuration.rows, rows_sources, data_rows_arrange_by)
        end
        columns_order, columns_hclust = finalize_order(
            graph.data.columns,
            graph.configuration.columns,
            columns_sources,
            data_columns_arrange_by,
            slant_columns_order,
            nothing,
            unordered_rows_hclust,
            reused_columns,
        )
        slant_rows_order, _ =
            slanted_orders(values[:, columns_order]; order_cols = false, squared_order = !slant_rows_is_pre_squared)
        rows_order, rows_hclust = finalize_order(
            graph.data.rows,
            graph.configuration.rows,
            rows_sources,
            data_rows_arrange_by,
            slant_rows_order,
            columns_order,
            columns_hclust,
            reused_rows,
        )
    elseif is_columns_slant_following
        unordered_columns_hclust = nothing
        if rows_sources.tree_source == SameTree
            unordered_columns_hclust = unordered_hclust(
                graph.data.columns,
                graph.configuration.columns,
                columns_sources,
                data_columns_arrange_by,
            )
        end
        rows_order, rows_hclust = finalize_order(
            graph.data.rows,
            graph.configuration.rows,
            rows_sources,
            data_rows_arrange_by,
            slant_rows_order,
            nothing,
            unordered_columns_hclust,
            reused_rows,
        )
        _, slant_columns_order =
            slanted_orders(values[rows_order, :]; order_rows = false, squared_order = !slant_columns_is_pre_squared)
        columns_order, columns_hclust = finalize_order(
            graph.data.columns,
            graph.configuration.columns,
            columns_sources,
            data_columns_arrange_by,
            slant_columns_order,
            rows_order,
            rows_hclust,
            reused_columns,
        )
    elseif same_source(graph.configuration.rows) !== nothing
        columns_order, columns_hclust = finalize_order(
            graph.data.columns,
            graph.configuration.columns,
            columns_sources,
            data_columns_arrange_by,
            slant_columns_order,
            nothing,
            nothing,
            reused_columns,
        )
        rows_order, rows_hclust = finalize_order(
            graph.data.rows,
            graph.configuration.rows,
            rows_sources,
            data_rows_arrange_by,
            slant_rows_order,
            columns_order,
            columns_hclust,
            reused_rows,
        )
    else
        rows_order, rows_hclust = finalize_order(
            graph.data.rows,
            graph.configuration.rows,
            rows_sources,
            data_rows_arrange_by,
            slant_rows_order,
            nothing,
            nothing,
            reused_rows,
        )
        columns_order, columns_hclust = finalize_order(
            graph.data.columns,
            graph.configuration.columns,
            columns_sources,
            data_columns_arrange_by,
            slant_columns_order,
            rows_order,
            rows_hclust,
            reused_columns,
        )
    end

    return HeatmapGraphPlacement(SidePlacement(rows_order, rows_hclust), SidePlacement(columns_order, columns_hclust))
end

"""
    heatmap_placement(graph::HeatmapGraph)::HeatmapGraphPlacement

Return the [`HeatmapGraphPlacement`](@ref) of a heatmap `graph`, that is, the final order of its rows and columns and
the trees they were placed by, without rendering it.

You can just write `graph.placement` instead of `heatmap_placement(graph)`. Either way the placement is only computed
once; showing the graph will reuse it, and vice versa.

Use this to list the entries in the order they are shown:

```julia
ordered_rows_names = graph.data.rows.entities.names[graph.placement.rows.order]
```

Use it to show several graphs in the same order, so they can be compared. Cluster one of them, then give the rest its
order (and, if they use the same groups, they will also have the same gaps):

```julia
graph.configuration.columns.order_source = GruvaeusWainerTreeReorder
other_graph.data.columns.entities.order = graph.placement.columns.order
```

If the graphs also show a dendogram, give them the tree instead of the order. This arranges them in the same order
*and* draws the same tree above each of them (this only makes sense if the graphs share the same columns, as the tree
refers to the original column indices):

```julia
graph.configuration.columns.dendogram_size = 60
other_graph.data.columns.arrangement.hclust = graph.placement.columns.hclust
other_graph.configuration.columns.dendogram_size = 60
```
"""
function heatmap_placement(graph::HeatmapGraph)::HeatmapGraphPlacement
    final_placement = graph.configuration.final_placement
    if final_placement === nothing
        graph.configuration.final_placement = final_placement = compute_heatmap_placement(graph)  # NOJET
    end
    return final_placement
end

"""
    reset_placement!(graph::HeatmapGraph)::Nothing

Forget the [`HeatmapGraphPlacement`](@ref) cached in the graph's `final_placement`, so that asking for the graph's
`placement` (or showing it) will compute it again. Call this after changing anything the placement was computed from.
"""
function reset_placement!(graph::HeatmapGraph)::Nothing
    graph.configuration.final_placement = nothing
    return nothing
end

"""
    reuse_placement!(graph::HeatmapGraph, previous_graph::HeatmapGraph)::Nothing

Reuse the placement cached in the `previous_graph` for each side of the `graph` which would be placed the same way. This
saves clustering or slanting a side again when the graph changed only in other ways (for example, its colors or its
titles).

A side is placed the same way if nothing its placement reads has changed (see the table in
[`HeatmapSideConfiguration`](@ref)). A side which copies the other side, or slants with or against it, also needs the
other side to be unchanged.

  - If both sides are placed the same way, the `graph` gets the placement of the `previous_graph`.
  - If only one side is, the placement of the `graph` is computed right away, keeping that side's placement.
  - If neither side is, nothing is done, and the placement is computed when it is needed, as usual.

Nothing is done if the `graph` already has its placement, or if the `previous_graph` doesn't have one.

The configuration is compared by value, and the data by identity (`===`). Changing data in place isn't noticed, so give
the `graph` new data instead (as for the cache of [`heatmap_placement`](@ref)).
"""
function reuse_placement!(graph::HeatmapGraph, previous_graph::HeatmapGraph)::Nothing
    previous_placement = previous_graph.configuration.final_placement
    if graph.configuration.final_placement !== nothing || previous_placement === nothing
        return nothing
    end

    reusable = reusable_placement_sides(previous_graph, graph)
    if reusable.is_rows_reusable && reusable.is_columns_reusable
        graph.configuration.final_placement = previous_placement
    elseif reusable.is_rows_reusable || reusable.is_columns_reusable
        graph.configuration.final_placement = compute_heatmap_placement(
            graph;
            reused_rows = reusable.is_rows_reusable ? previous_placement.rows : nothing,
            reused_columns = reusable.is_columns_reusable ? previous_placement.columns : nothing,
        )
    end
    return nothing
end

# What the placement of a side reads (see the table in `HeatmapSideConfiguration`), for deciding whether a placement
# computed before can be reused.
struct SidePlacementInputs
    side_data::HeatmapSideData
    side_configuration::HeatmapSideConfiguration
    sources::SideSources
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}}
    n_entries::Int
    other_side_data::HeatmapSideData
    other_sources::SideSources
    other_mask::Maybe{Union{AbstractVector{Bool}, BitVector}}
    matrix::AbstractMatrix{<:Real}
    log_base::Maybe{LogBase}
    log_regularization::Float32
end

# The placement inputs of the rows and of the columns of a graph.
function sides_placement_inputs(graph::HeatmapGraph)::Tuple{SidePlacementInputs, SidePlacementInputs}
    matrix = entries_values(graph)
    n_rows, n_columns = Core.invokelatest(matrix_size, matrix)::Tuple{Int, Int}
    rows_sources = side_sources(graph.data.rows, graph.configuration.rows)
    columns_sources = side_sources(graph.data.columns, graph.configuration.columns)
    rows_mask, columns_mask = placement_masks(graph)
    scale = graph.configuration.entries.colors.scale
    rows_inputs = SidePlacementInputs(
        graph.data.rows,
        graph.configuration.rows,
        rows_sources,
        rows_mask,
        n_rows,
        graph.data.columns,
        columns_sources,
        columns_mask,
        matrix,
        scale.log_base,
        scale.log_regularization,
    )
    columns_inputs = SidePlacementInputs(
        graph.data.columns,
        graph.configuration.columns,
        columns_sources,
        columns_mask,
        n_columns,
        graph.data.rows,
        rows_sources,
        rows_mask,
        matrix,
        scale.log_base,
        scale.log_regularization,
    )
    return (rows_inputs, columns_inputs)
end

# Whether each side of a heatmap `graph` would be placed exactly as the same side of the `previous_graph`, so the
# placement computed for it can be reused. Configuration is compared by value, and data by identity (`===`), so data
# changed in place isn't noticed.
function reusable_placement_sides(
    previous_graph::HeatmapGraph,
    graph::HeatmapGraph,
)::@NamedTuple{is_rows_reusable::Bool, is_columns_reusable::Bool}
    previous_rows_inputs, previous_columns_inputs = sides_placement_inputs(previous_graph)
    rows_inputs, columns_inputs = sides_placement_inputs(graph)
    is_rows_unchanged = is_side_placement_unchanged(previous_rows_inputs, rows_inputs)
    is_columns_unchanged = is_side_placement_unchanged(previous_columns_inputs, columns_inputs)

    # A side computed from the other side, before or after the change, also needs the other side to be unchanged.
    is_rows_reusable =
        is_rows_unchanged &&
        (is_columns_unchanged || !(is_tied_to_other_side(previous_rows_inputs) || is_tied_to_other_side(rows_inputs)))
    is_columns_reusable =
        is_columns_unchanged && (
            is_rows_unchanged ||
            !(is_tied_to_other_side(previous_columns_inputs) || is_tied_to_other_side(columns_inputs))
        )

    return (; is_rows_reusable, is_columns_reusable)
end

# Whether everything the placement of a side reads is as before, except for the placement of the other side.
function is_side_placement_unchanged(previous_inputs::SidePlacementInputs, inputs::SidePlacementInputs)::Bool
    sources = inputs.sources
    previous_arrangement = previous_inputs.side_data.arrangement
    arrangement = inputs.side_data.arrangement
    # Validation allows the `linkage`, `metric` and `arrange_by` only where they are read.
    if previous_inputs.n_entries != inputs.n_entries ||
       previous_inputs.sources != sources ||
       previous_inputs.mask !== inputs.mask ||
       previous_inputs.side_data.entities.order !== inputs.side_data.entities.order ||
       previous_arrangement.order_by.vector !== arrangement.order_by.vector ||
       previous_arrangement.hclust !== arrangement.hclust ||
       previous_arrangement.arrange_by !== arrangement.arrange_by ||
       previous_inputs.side_configuration.linkage != inputs.side_configuration.linkage ||
       previous_inputs.side_configuration.metric != inputs.side_configuration.metric
        return false
    end

    # Groups may also be given just for their gaps.
    if sources.tree_source == ClusteredTree && (
        previous_arrangement.groups.vector !== arrangement.groups.vector ||
        previous_arrangement.subgroups.vector !== arrangement.subgroups.vector
    )
        return false
    end

    is_slanted = is_slanted_order(sources.order_source)
    is_matrix_read =
        arrangement.arrange_by === nothing &&
        (sources.tree_source == ClusteredTree || sources.tree_source == OrderTree || is_slanted)
    if is_matrix_read && (
        previous_inputs.matrix !== inputs.matrix ||
        previous_inputs.other_mask !== inputs.other_mask ||
        previous_inputs.log_base != inputs.log_base ||
        previous_inputs.log_regularization != inputs.log_regularization
    )
        return false
    end

    # A change of the other side may change how a slanted side is tied to it.
    return !is_slanted || (
        is_slanted_jointly(previous_inputs) == is_slanted_jointly(inputs) &&
        is_slant_following(previous_inputs) == is_slant_following(inputs) &&
        (previous_inputs.other_sources.order_source == SameOrder) == (inputs.other_sources.order_source == SameOrder)
    )
end

# Whether the placement of a side is computed from the other side: it copies its order or tree, slants against its
# final order, or slants together with it.
function is_tied_to_other_side(inputs::SidePlacementInputs)::Bool
    return inputs.sources.order_source == SameOrder ||
           inputs.sources.tree_source == SameTree ||
           is_slant_following(inputs) ||
           is_slanted_jointly(inputs)
end

# Whether a side slants the entries against the final order of the other side.
function is_slant_following(inputs::SidePlacementInputs)::Bool
    return is_entries_slant_following(inputs.side_data, inputs.sources, inputs.other_side_data, inputs.other_sources)
end

# Whether a side slants the entries together with the other side.
function is_slanted_jointly(inputs::SidePlacementInputs)::Bool
    return is_slanted_order(inputs.sources.order_source) &&
           inputs.other_sources.order_source == inputs.sources.order_source &&
           prefer_data(inputs.side_data.arrangement.arrange_by, inputs.matrix) ===
           prefer_data(inputs.other_side_data.arrangement.arrange_by, inputs.matrix)
end

# Only a heatmap has a computed placement, so only a heatmap has this property; any other graph will complain there's
# no such field.
function Common.graph_property(graph::HeatmapGraph, ::Val{:placement})::HeatmapGraphPlacement
    return heatmap_placement(graph)
end

"""
    heatmap_data_size(graph::HeatmapGraph; cell_size::GenericSize{<:Maybe{<:Real}})::MaybePixelSize

The size in pixels of the data area of a heatmap `graph` whose cells are of the `cell_size` (in pixels, possibly less
than one). The columns give the width, and the rows the height. Each is the cell's size times the number of the side's
shown entries, plus the gaps between its groups, rounded up. A `nothing` dimension stays `nothing`.

Set the result as the figure's `data_size` to show the cells at this size. Compute it again whenever the shown entries
or their groups change:

```julia
graph.configuration.figure.data_size = heatmap_data_size(graph; cell_size = GenericSize(; width = 0.5, height = 10.0))
```
"""
function heatmap_data_size(graph::HeatmapGraph; cell_size::GenericSize{<:Maybe{<:Real}})::MaybePixelSize
    n_shown_rows, n_shown_columns = n_shown_entries(graph)
    gap_pixels = data_gap_pixels(graph)
    return MaybePixelSize(;
        width = side_data_pixels(
            ValidationContext(["cell_size", "width"]),
            cell_size.width;
            n_entries = n_shown_columns,
            gap_pixels = gap_pixels.width,
        ),
        height = side_data_pixels(
            ValidationContext(["cell_size", "height"]),
            cell_size.height;
            n_entries = n_shown_rows,
            gap_pixels = gap_pixels.height,
        ),
    )
end

"""
    heatmap_cell_size(graph::HeatmapGraph; data_size::PixelSize)::GenericSize{Float32}

The size in pixels of the cells of a heatmap `graph` whose data area is of the `data_size`, the reverse of
[`heatmap_data_size`](@ref). The columns give the width, and the rows the height. Each is what the gaps between the
side's groups leave of the data area, divided by the number of the side's shown entries.

For example, the size of the cells of the graph as it was last shown:

```julia
data_rectangle = graph.sizes.data
cell_size = heatmap_cell_size(graph; data_size = PixelSize(data_rectangle.width, data_rectangle.height))
```
"""
function heatmap_cell_size(graph::HeatmapGraph; data_size::PixelSize)::GenericSize{Float32}
    n_shown_rows, n_shown_columns = n_shown_entries(graph)
    gap_pixels = data_gap_pixels(graph)
    validate_is_above(ValidationContext(["data_size", "width"]), data_size.width, gap_pixels.width)
    validate_is_above(ValidationContext(["data_size", "height"]), data_size.height, gap_pixels.height)
    return GenericSize{Float32}(;
        width = (data_size.width - gap_pixels.width) / n_shown_columns,
        height = (data_size.height - gap_pixels.height) / n_shown_rows,
    )
end

# The number of shown rows and shown columns of a heatmap `graph`.
function n_shown_entries(graph::HeatmapGraph)::Tuple{Int, Int}
    matrix = graph.data.entries.matrix
    @assert matrix !== nothing
    rows_mask = graph.data.rows.entities.mask
    columns_mask = graph.data.columns.entities.mask
    n_rows, n_columns = matrix_size(matrix)
    n_shown_rows = rows_mask === nothing ? n_rows : n_shown(rows_mask)
    n_shown_columns = columns_mask === nothing ? n_columns : n_shown(columns_mask)
    return (n_shown_rows, n_shown_columns)
end

# The pixels of the gaps inside the data area of a `graph` along each of its dimensions.
function data_gap_pixels(graph::HeatmapGraph)::PixelSize
    gaps = data_gaps(graph)
    return PixelSize(sum(last, gaps.width; init = 0), sum(last, gaps.height; init = 0))
end

# The pixels of the data area along a side of a heatmap whose `n_entries` shown entries have the `cell_size`, with
# `gap_pixels` of gaps between their groups, or `nothing` if the `cell_size` is `nothing`.
function side_data_pixels(::ValidationContext, ::Nothing; n_entries::Integer, gap_pixels::Integer)::Nothing  # NOLINT
    return nothing
end

function side_data_pixels(context::ValidationContext, cell_size::Real; n_entries::Integer, gap_pixels::Integer)::Int
    validate_is_above(context, cell_size, 0)
    # A cell size computed by `heatmap_cell_size` is a `Float32`, whose rounding error would make `ceil` add a whole
    # pixel to the data size it came from, so the pixels are rounded to a hundredth first.
    return ceil(Int, round(Float64(cell_size) * n_entries + gap_pixels; digits = 2))
end

# The entries of a side which are shown, in the order they are shown in: the order of the data without the hidden
# entries, reversed if the `origin` places the first entry at the far end of the axis.
function displayed_order(
    order::AbstractVector{T},
    mask::Maybe{Union{AbstractVector{Bool}, BitVector}},
    is_reversed::Bool,
)::AbstractVector{<:Integer} where {T <: Integer}
    if mask !== nothing
        order = T[index for index in order if mask[index]]
    end
    return is_reversed ? reverse(order) : order
end

# The tree of the shown entries of a side: the tree of the data with the hidden entries pruned out of it, and the
# remaining leaves renumbered to the positions of the shown entries. A merge left with a single subtree is dropped, and
# that subtree takes its place.
function displayed_hclust(clusters::Hclust, ::Nothing)::Hclust
    return clusters
end

function displayed_hclust(clusters::Hclust, mask::Union{AbstractVector{Bool}, BitVector})::Hclust
    shown_positions = cumsum(mask)
    n_merges = size(clusters.merges, 1)

    # The pruned node each merge maps to: a leaf (negative) or a merge (positive) of the pruned tree, or `nothing` if it
    # held only hidden leaves.
    pruned_node_per_merge = Vector{Maybe{Int}}(undef, n_merges)

    function pruned_node(node::Integer)::Maybe{Int}
        if node < 0
            return mask[-node] ? -shown_positions[-node] : nothing
        else
            return pruned_node_per_merge[node]
        end
    end

    # Clustering's `Hclust` holds its merges and order as `Int`.
    pruned_merges = Int[]
    pruned_heights = eltype(clusters.heights)[]
    for merge_index in 1:n_merges
        left_node = pruned_node(clusters.merges[merge_index, 1])
        right_node = pruned_node(clusters.merges[merge_index, 2])
        if left_node === nothing
            pruned_node_per_merge[merge_index] = right_node
        elseif right_node === nothing
            pruned_node_per_merge[merge_index] = left_node
        else
            push!(pruned_merges, left_node, right_node)
            push!(pruned_heights, clusters.heights[merge_index])
            pruned_node_per_merge[merge_index] = length(pruned_heights)
        end
    end

    pruned_order = Int[shown_positions[index] for index in clusters.order if mask[index]]

    return Hclust(permutedims(reshape(pruned_merges, 2, :)), pruned_heights, pruned_order, clusters.linkage)
end

# The final order and tree of a side from its resolved sources: the target order, if the order source names one, then
# the tree, if one is needed, reordered toward the target unless built around it. The `same_order` and `same_hclust`
# are the final order and tree of the other side, for the sources copying from it. The `data_arrange_by` holds the
# entries of the side in its columns. A `reused` placement is returned as is.
function finalize_order(
    side_data::HeatmapSideData,
    side_configuration::HeatmapSideConfiguration,
    sources::SideSources,
    data_arrange_by::AbstractMatrix{<:Real},
    slant_order::Maybe{AbstractVector{<:Integer}},
    same_order::Maybe{AbstractVector{<:Integer}},
    same_hclust::Maybe{Hclust},
    reused::Maybe{SidePlacement},
)::Tuple{AbstractVector{<:Integer}, Maybe{Hclust}}
    if reused !== nothing
        return (reused.order, reused.hclust)
    end

    tree_source = sources.tree_source
    order_source = sources.order_source

    if order_source == GivenOrder
        target_order = given_entities_order(side_data)
    elseif order_source == EntryOrder
        target_order = collect(1:size(data_arrange_by, 2))
    elseif is_slanted_order(order_source)
        target_order = slant_order
    elseif order_source == SameOrder
        target_order = same_order
    else
        @assert is_tree_order(order_source)
        target_order = nothing
    end

    if tree_source === nothing
        @assert target_order !== nothing
        return (target_order, nothing)
    end

    if tree_source == GivenTree
        clusters = side_data.arrangement.hclust
    elseif tree_source == SameTree
        clusters = same_hclust
    elseif tree_source == OrderTree
        @assert target_order !== nothing
        distances, linkage = side_distances(side_configuration, data_arrange_by)
        clusters = ehclust(distances; order = target_order, linkage)
        return (target_order, clusters)
    else
        @assert tree_source == ClusteredTree
        if is_tree_reorder(order_source)
            branchorder = hclust_branchorder(order_source)
        else
            @assert target_order !== nothing
            # Reordering the branches inside `ehclust` keeps its numbered groups and subgroups in the order of their
            # numbers.
            branchorder = target_ranks(side_data, target_order)
        end
        clusters = clustered_hclust(side_data, side_configuration, data_arrange_by, branchorder)
        return (clusters.order, clusters)
    end
    @assert clusters !== nothing

    if target_order !== nothing
        clusters = reorder_hclust(clusters; order = target_order)
    end
    return (clusters.order, clusters)
end

# The rank of each entry in the `target_order` once its entries are stably sorted by their numbered groups and
# subgroups. A merge of a tree ordered by these ranks orders its children by their places among the entries of their
# numbered group and subgroup, so the entries of other ones don't weigh in.
function target_ranks(side_data::HeatmapSideData, target_order::AbstractVector{<:Integer})::Vector{Int}
    groups = side_data.arrangement.groups.vector
    subgroups = side_data.arrangement.subgroups.vector
    group_codes = groups isa AbstractVector{<:Real} ? groups : nothing
    subgroup_codes = subgroups isa AbstractVector{<:Real} ? subgroups : nothing
    entries_order = sort(
        target_order;
        by = entry -> (
            group_codes === nothing ? 0 : group_codes[entry],
            subgroup_codes === nothing ? 0 : subgroup_codes[entry],
        ),
        alg = MergeSort,
    )
    return invperm(entries_order)
end

# The tree of a side before its order is known, for the other side to copy (`SameTree`) when the order of this side
# is a slant which follows the final order of the other side. Validation forbids an `OrderTree` in this case.
function unordered_hclust(
    side_data::HeatmapSideData,
    side_configuration::HeatmapSideConfiguration,
    sources::SideSources,
    data_arrange_by::AbstractMatrix{<:Real},
)::Hclust
    if sources.tree_source == GivenTree
        clusters = side_data.arrangement.hclust
        @assert clusters !== nothing
        return clusters
    end
    @assert sources.tree_source == ClusteredTree
    return clustered_hclust(side_data, side_configuration, data_arrange_by, nothing)
end

# Cluster the entries of a side, constrained by its groups and subgroups, ordering the branches by the `branchorder`.
function clustered_hclust(
    side_data::HeatmapSideData,
    side_configuration::HeatmapSideConfiguration,
    data_arrange_by::AbstractMatrix{<:Real},
    branchorder::Union{Symbol, AbstractVector{<:Integer}, Nothing},
)::Hclust
    distances, linkage = side_distances(side_configuration, data_arrange_by)
    return Core.invokelatest(
        ehclust,
        distances;
        linkage,
        groups = hclust_groups(side_data.arrangement.groups.vector),
        subgroups = hclust_groups(side_data.arrangement.subgroups.vector),
        branchorder,
    )::Hclust{Float32}
end

# The groups (or subgroups) of a side as `ehclust` takes them. Numbered groups which aren't integers become integers in
# the same order.
function hclust_groups(groups::Maybe{AbstractVector})::Maybe{AbstractVector}
    if groups isa AbstractVector{<:Real} && !(groups isa AbstractVector{<:Integer})
        sorted_groups = sort!(unique(groups))
        return Int[searchsortedfirst(sorted_groups, group) for group in groups]
    else
        return groups
    end
end

# The distances between the entries of a side (the columns of the `data_arrange_by`), and the linkage to cluster them
# by.
function side_distances(
    side_configuration::HeatmapSideConfiguration,
    data_arrange_by::AbstractMatrix{<:Real},
)::Tuple{Matrix{Float32}, Symbol}
    configuration_linkage = side_configuration.linkage
    if configuration_linkage === nothing
        configuration_linkage = WardLinkage
    end

    configuration_metric = side_configuration.metric
    if configuration_metric === nothing
        configuration_metric = Euclidean()
    end

    distances = convert(Matrix{Float32}, pairwise(configuration_metric, data_arrange_by; dims = 2))

    fill_undefined_distances!(distances, configuration_metric, data_arrange_by)
    return (distances, hclust_linkage(configuration_linkage))
end

# A metric gives a `NaN` distance between two entries if it can't compare them because one of them is flat: constant
# under `CorrDist`, or all zero under `CosineDist`. Two flat entries are as similar as can be, so their distance is 0. A
# flat entry has no correlation with any other entry, so their distance is 1. Under any other metric, a `NaN` distance
# is 1.
function fill_undefined_distances!(
    distances::Matrix{Float32},
    metric::PreMetric,
    data_arrange_by::AbstractMatrix{<:Real},
)::Nothing
    is_flat_per_entry = flat_entries_mask(metric, data_arrange_by)
    for column_index in axes(distances, 2)
        for row_index in axes(distances, 1)
            if isnan(distances[row_index, column_index])
                is_flat_pair = is_flat_per_entry[row_index] && is_flat_per_entry[column_index]
                distances[row_index, column_index] = is_flat_pair ? 0 : 1
            end
        end
    end
    return nothing
end

# Whether each entry (a column of the `data_arrange_by`) is flat under the `metric` (see `fill_undefined_distances!`).
function flat_entries_mask(metric::PreMetric, data_arrange_by::AbstractMatrix{<:Real})::Vector{Bool}
    if metric isa CorrDist
        return Bool[all(==(first(values)), values) for values in eachcol(data_arrange_by)]
    elseif metric isa CosineDist
        return Bool[all(iszero, values) for values in eachcol(data_arrange_by)]
    else
        return zeros(Bool, size(data_arrange_by, 2))
    end
end

function hclust_linkage(linkage::HeatmapLinkage)::Symbol
    if linkage == SingleLinkage
        return :single
    elseif linkage == AverageLinkage
        return :average
    elseif linkage == CompleteLinkage
        return :complete
    elseif linkage == WardLinkage
        return :ward
    elseif linkage == WardPreSquaredLinkage
        return :ward_presquared
    else
        @assert false
    end
end

function hclust_branchorder(order_source::OrderSource)::Symbol
    if order_source == RCompatibleTreeReorder
        return :r
    elseif order_source == GruvaeusWainerTreeReorder
        return :gruvaeus_wainer
    elseif order_source == BandedAntiRobinsonTreeReorder
        return :banded_anti_robinson
    else
        @assert false
    end
end

function push_dendogram_trace!(;
    traces::Vector{GenericTrace},
    clusters::Hclust,
    values_orientation::ValuesOrientation,
    dendogram_line::LineConfiguration,
    position_per_entry::Maybe{AbstractVector{<:Real}},
    basis_sub_graph::SubGraph,
    values_sub_graph::SubGraph,
)::Tuple{Real, AbstractVector{<:Union{AbstractFloat, Missing}}}
    values, heights = dendogram_coordinates(clusters, position_per_entry)

    if values_orientation == VerticalValues
        xs = values
        ys = heights
    elseif values_orientation == HorizontalValues
        ys = values
        xs = heights
    else
        @assert false
    end

    xaxis_index, _, yaxis_index, _ = plotly_sub_graph_axes(; basis_sub_graph, values_sub_graph, values_orientation)

    push!(
        traces,
        Core.invokelatest(
            scatter;
            x = xs,
            y = ys,
            x0 = nothing,
            y0 = nothing,
            xaxis = plotly_axis("x", xaxis_index; short = true),
            yaxis = plotly_axis("y", yaxis_index; short = true),
            mode = "lines",
            name = "",
            line_width = dendogram_line.width,
            line_color = prefer_data(dendogram_line.color, "black"),
            line_dash = plotly_line_dash(prefer_data(dendogram_line.style, SolidLine)),
            showlegend = false,
            hoverinfo = "skip",
            # The entries of the rows lie along the Y axis.
            uid = trace_uid("Dendogram", values_orientation == HorizontalValues ? "rows" : "columns", nothing),
        )::GenericTrace{Dict{Symbol, Any}},
    )

    # The trace holds the `values`, so updating them in place moves the dendogram along the axis of the entries.
    return (maximum(skipmissing(heights)), values)
end

function dendogram_coordinates(
    clusters::Hclust,
    position_per_entry::Maybe{AbstractVector{<:Real}},
)::Tuple{AbstractVector{<:Union{AbstractFloat, Missing}}, AbstractVector{<:Union{AbstractFloat, Missing}}}
    # The separators between the line segments are `missing` (serialized as JSON `null`, which breaks the line) rather
    # than `NaN`, which the JSON writer used by `to_html` rejects.
    values = Union{Float32, Missing}[]
    heights = Union{Float32, Missing}[]

    n_values = length(clusters.order)
    @assert size(clusters.merges, 1) == n_values - 1
    value_per_node = Vector{Float32}(undef, n_values * 2 - 1)
    height_per_node = Vector{Float32}(undef, n_values * 2 - 1)
    height_per_node[1:n_values] .= 0

    @assert position_per_entry === nothing || length(position_per_entry) == n_values
    for (position, index) in enumerate(clusters.order)
        value_per_node[index] = position_per_entry === nothing ? position : position_per_entry[position]
    end

    for merge_index in 1:(n_values - 1)
        left_merge_index, right_merge_index = clusters.merges[merge_index, :]
        height = clusters.heights[merge_index]

        @assert left_merge_index != 0
        @assert right_merge_index != 0
        @assert height >= 0

        left_node_index = left_merge_index < 0 ? -left_merge_index : left_merge_index + n_values
        right_node_index = right_merge_index < 0 ? -right_merge_index : right_merge_index + n_values

        left_value = value_per_node[left_node_index]
        right_value = value_per_node[right_node_index]

        left_height = height_per_node[left_node_index]
        right_height = height_per_node[right_node_index]

        middle_value = (left_value + right_value) / 2

        push!(values, left_value, left_value, right_value, right_value, missing)
        push!(heights, left_height, height, height, right_height, missing)

        value_per_node[merge_index + n_values] = middle_value
        height_per_node[merge_index + n_values] = height
    end

    return (values, heights)
end

# The gap before each shown entry of a side, in pixels (0 for none), in the order they are shown, or `nothing` if the
# side has no gaps. A boundary between the groups is also a boundary between the subgroups, and gets the groups' gap.
function entries_gap_pixels(
    order::AbstractVector{<:Integer},
    groups::Maybe{AbstractVector},
    subgroups::Maybe{AbstractVector},
    side_configuration::HeatmapSideConfiguration,
)::Maybe{Vector{Int32}}
    groups_gap = side_configuration.groups_gap
    subgroups_gap = side_configuration.subgroups_gap

    has_groups_gap = groups !== nothing && groups_gap > 0
    has_subgroups_gap = subgroups !== nothing && subgroups_gap > 0
    if !has_groups_gap && !has_subgroups_gap
        return nothing
    end

    gap_pixels_per_entry = zeros(Int32, length(order))
    prev_group = has_groups_gap ? groups[order[1]] : nothing
    prev_subgroup = has_subgroups_gap ? subgroups[order[1]] : nothing
    for (entry_position, entry_index) in enumerate(order)
        if has_groups_gap && groups[entry_index] != prev_group
            gap_pixels_per_entry[entry_position] = groups_gap
        elseif has_subgroups_gap && subgroups[entry_index] != prev_subgroup
            gap_pixels_per_entry[entry_position] = subgroups_gap
        end
        if has_groups_gap
            prev_group = groups[entry_index]
        end
        if has_subgroups_gap
            prev_subgroup = subgroups[entry_index]
        end
    end

    if all(==(0), gap_pixels_per_entry)
        return nothing
    end
    return gap_pixels_per_entry
end

# The gap before each shown entry of a side, in data units, from its `gap_pixels_per_entry` (see
# `entries_gap_pixels`), or `nothing` if the side has no gaps. Each entry is 1 unit wide, and a gap's width is converted
# from pixels so the entries and the gaps together fill the `pixel_length` of the heatmap's part of the axis.
function entries_gaps(::Nothing; pixel_length::Real)::Nothing  # NOLINT
    return nothing
end

function entries_gaps(gap_pixels_per_entry::AbstractVector{<:Integer}; pixel_length::Real)::Vector{Float32}
    # Each entry takes an equal share of what the gaps leave of the axis. The figure's size makes this positive.
    n_entries = length(gap_pixels_per_entry)
    entry_pixels = (pixel_length - sum(gap_pixels_per_entry)) / n_entries
    @assert entry_pixels > 0
    return Float32.(gap_pixels_per_entry ./ entry_pixels)
end

function data_overheads(graph::HeatmapGraph)::PixelsSpent
    # The annotations and the dendogram of the rows are stacked along the horizontal axis, beside the columns, and those
    # of the columns along the vertical axis, beside the rows.
    return PixelsSpent(
        sub_graphs_overheads(;
            n_annotations = length(side_annotations(graph.data.rows)),
            annotation_size = graph.configuration.rows.annotations,
            dendogram_size = graph.configuration.rows.dendogram_size,
        ),
        sub_graphs_overheads(;
            n_annotations = length(side_annotations(graph.data.columns)),
            annotation_size = graph.configuration.columns.annotations,
            dendogram_size = graph.configuration.columns.dendogram_size,
        ),
    )
end

function data_leading_overheads(graph::HeatmapGraph)::PixelSize
    # The annotations of the rows are left of the heatmap (their dendogram is right of it), and the dendogram of the
    # columns is above it (their annotations are below it).
    rows_annotation_size = graph.configuration.rows.annotations
    return PixelSize(
        length(side_annotations(graph.data.rows)) * (rows_annotation_size.size + rows_annotation_size.gap),
        graph.configuration.columns.dendogram_size,
    )
end

function data_gaps(graph::HeatmapGraph)::PixelsSpent
    # The columns lie along the horizontal axis, and the rows along the vertical one.
    placement = heatmap_placement(graph)
    return PixelsSpent(
        side_gaps("columns", placement.columns, graph.data.columns, graph.configuration.columns),
        side_gaps("rows", placement.rows, graph.data.rows, graph.configuration.rows),
    )
end

# The pixels of the gaps between the groups of the shown entries of a side, for `data_gaps`.
function side_gaps(
    side_name::AbstractString,
    side_placement::SidePlacement,
    side_data::HeatmapSideData,
    side_configuration::HeatmapSideConfiguration,
)::Vector{Pair{String, Int}}
    gap_pixels_per_entry = entries_gap_pixels(
        displayed_order(side_placement.order, side_data.entities.mask, false),
        side_data.arrangement.groups.vector,
        side_data.arrangement.subgroups.vector,
        side_configuration,
    )
    if gap_pixels_per_entry === nothing
        return Pair{String, Int}[]
    end
    return ["gaps between the $(side_name) groups" => sum(gap_pixels_per_entry)]
end

function least_net_data_size(graph::HeatmapGraph)::PixelSize
    # Each side may have at most its `max_entries_per_pixel`.
    n_shown_rows, n_shown_columns = n_shown_entries(graph)
    minimal_net_data_size = graph.configuration.figure.minimal_net_data_size
    return PixelSize(
        max(minimal_net_data_size.width, cld(n_shown_columns, graph.configuration.columns.max_entries_per_pixel)),
        max(minimal_net_data_size.height, cld(n_shown_rows, graph.configuration.rows.max_entries_per_pixel)),
    )
end

# The number of rows and columns of a `matrix`. A function barrier for its type.
function matrix_size(matrix::AbstractMatrix)::Tuple{Int, Int}
    return (size(matrix, 1), size(matrix, 2))
end

# The number of entries a `mask` shows. A function barrier for its type.
function n_shown(mask::AbstractVector{Bool})::Int
    return count(mask)
end

# The center of each shown entry of a side, in data units, from the `gap_per_entry` (see `entries_gaps`): the first is
# at 1, and each is 1 past the previous one, plus its gap. Without gaps, this is `nothing` too.
function entries_centers(::Nothing)::Nothing
    return nothing
end

function entries_centers(gap_per_entry::AbstractVector{<:Real})::Vector{Float32}
    center_per_entry = Vector{Float32}(undef, length(gap_per_entry))
    center = 0.0
    for (entry_position, gap) in enumerate(gap_per_entry)
        center += gap + 1
        center_per_entry[entry_position] = center
    end
    return center_per_entry
end

# The length in pixels of the heatmap's own part of an axis whose plot is `plot_pixel_length` long: what the
# `n_annotations` annotations of the `annotation_size` and the dendogram of the `dendogram_size` leave of it.
function entries_pixel_length(;
    plot_pixel_length::Real,
    n_annotations::Integer,
    annotation_size::AnnotationSize,
    dendogram_size::Maybe{Integer},
)::Float64
    domain = plotly_sub_graph_domain(
        SubGraph(;
            index = 1,
            n_graphs = 1,
            graphs_gap = nothing,
            n_annotations,
            annotation_size,
            dendogram_size,
            pixel_length = plot_pixel_length,
        ),
    )
    if domain === nothing
        return plot_pixel_length
    else
        return (domain[2] - domain[1]) * plot_pixel_length
    end
end

# The rectangles which cover the gaps of a side (of its `gap_per_entry`), in the `color` of the plot's background. Each
# spans the heatmap and the side's annotations, but not its dendogram, whose lines cross the gaps. Plotly may draw the
# heatmap at a coarser resolution than the annotations, so a gap could otherwise be narrower in one than in the other,
# or vanish from the heatmap. The `axis_index` is of the axis along the side. The side has `n_annotations` of the
# `annotation_size`, beside the `dendogram_size`, along the `pixel_length` of the other axis.
function gaps_shapes(;
    gap_per_entry::Maybe{AbstractVector{<:Real}},
    is_rows::Bool,
    axis_index::Maybe{Integer},
    n_annotations::Integer,
    annotation_size::AnnotationSize,
    dendogram_size::Maybe{Integer},
    pixel_length::Real,
    color::AbstractString,
)::Vector{Dict{String, Any}}
    shapes = Dict{String, Any}[]
    if gap_per_entry === nothing
        return shapes
    end

    across_low = 1.0
    across_high = 0.0
    for index in vcat([1], -(1:n_annotations))
        domain = plotly_sub_graph_domain(
            SubGraph(;
                index,
                n_graphs = 1,
                graphs_gap = nothing,
                n_annotations,
                annotation_size,
                dendogram_size,
                pixel_length,
            ),
        )
        if domain === nothing
            domain = [0.0, 1.0]
        end
        across_low = min(across_low, domain[1])
        across_high = max(across_high, domain[2])
    end

    boundary = 0.5
    for gap in gap_per_entry
        if gap > 0
            along_ref = plotly_axis(is_rows ? "y" : "x", axis_index; short = true)
            along = (along_ref, boundary, boundary + gap)
            across = ("paper", across_low, across_high)
            x_ref, x0, x1 = is_rows ? across : along
            y_ref, y0, y1 = is_rows ? along : across
            push!(
                shapes,
                Dict{String, Any}(
                    Pair{String, Any}[
                        "type" => "rect",
                        "xref" => x_ref,
                        "x0" => x0,
                        "x1" => x1,
                        "yref" => y_ref,
                        "y0" => y0,
                        "y1" => y1,
                        "fillcolor" => color,
                        "line" => Dict("width" => 0),
                        "layer" => "above",
                    ],
                ),
            )
            boundary += gap
        end
        boundary += 1
    end
    return shapes
end

# Add to the `pixel_patches` how `SOME_GRAPHS_SCRIPT` moves the entries of one side of a heatmap (its `name` is `"rows"`
# or `"columns"`) when the plot is drawn at another size: the scalar of the side's gaps (of its `gap_pixels_per_entry`),
# and every field which places something along the side in data units, each affine in that scalar. These are the
# fields of the `traces` which hold the side's `position_per_entry`, `boundaries` or `dendogram_values` (of its
# `clusters`), and in the `layout`, the ticks and the range of the side's axis (the `axis_letter` axis of the
# `axis_index`), the ticks of its far axis of names (of the `far_axis_index`, if any), and the shapes which cover the
# side's gaps (the blank entries of its `padded_order`). The ticks are of the side's `ticks`, placed as its
# `side_configuration` says. The side's own part of the axis is `part[1] * L + part[2]` pixels, where `L` is the plot's
# length along it. Across the plot, the shapes span the fractions whose `across_coefficients` (the `base` and `rate` of
# the low and high ends) are of the `across_scalar`.
function add_heatmap_side_pixel_patches!(
    pixel_patches::PixelPatches;
    traces::AbstractVector{<:GenericTrace},
    layout::Layout,
    name::AbstractString,
    axis_letter::AbstractString,
    axis_index::Maybe{Integer},
    far_axis_index::Maybe{Integer},
    ticks::Maybe{SideTicks},
    side_configuration::HeatmapSideConfiguration,
    gap_pixels_per_entry::AbstractVector{<:Integer},
    padded_order::AbstractVector{<:Integer},
    position_per_entry::AbstractVector{<:Real},
    boundaries::AbstractVector{<:Real},
    clusters::Maybe{Hclust},
    dendogram_values::Maybe{AbstractVector},
    part::AbstractVector{<:Real},
    across_scalar::AbstractString,
    across_coefficients::Tuple{AbstractVector{<:Real}, AbstractVector{<:Real}},
)::Nothing
    n_entries = length(gap_pixels_per_entry)
    add_pixel_scalar!(
        pixel_patches,
        name;
        axis = axis_letter,
        entries = n_entries,
        gap_pixels = sum(gap_pixels_per_entry),
        part,
    )

    # Each gap is its pixels times the scalar, so any two positive values of the scalar give the coefficients.
    positions_of(scalar::Real)::Vector{Float32} = entries_centers(gap_pixels_per_entry .* Float64(scalar))
    positions_coefficients = affine_coefficients(positions_of, 1, 2)
    boundaries_coefficients =
        affine_coefficients(scalar -> heatmap_boundaries(n_entries, gap_pixels_per_entry .* Float64(scalar)), 1, 2)
    patched_vectors = Tuple{AbstractVector, Tuple{Any, Any}}[
        (position_per_entry, positions_coefficients),
        (boundaries, boundaries_coefficients),
    ]
    if clusters !== nothing
        @assert dendogram_values !== nothing
        push!(
            patched_vectors,
            (
                dendogram_values,
                affine_coefficients(scalar -> dendogram_coordinates(clusters, positions_of(scalar))[1], 1, 2),
            ),
        )
    end

    for (trace_index, trace) in enumerate(traces)
        for (field, value) in pairs(trace)
            for (vector, (base, rate)) in patched_vectors
                if value === vector
                    add_pixel_patch!(
                        pixel_patches;
                        trace = trace_index - 1,
                        path = String(field),
                        scalar = name,
                        base,
                        rate,
                    )
                end
            end
        end
    end

    axis = plotly_axis(axis_letter, axis_index)
    axis_fields = layout[Symbol(axis)]
    positions_base, positions_rate = positions_coefficients
    if ticks !== nothing
        ticks_positions_of(scalar::Real)::AbstractVector{<:Real} = ticks_positions(ticks, positions_of(scalar))
        add_ticks_pixel_patch!(
            pixel_patches;
            layout,
            axis,
            name,
            ticks_values_of = scalar -> main_names_entries(side_configuration, ticks_positions_of(scalar)),
        )
        if far_axis_index !== nothing
            add_ticks_pixel_patch!(
                pixel_patches;
                layout,
                axis = plotly_axis(axis_letter, far_axis_index),
                name,
                ticks_values_of = scalar -> far_names_entries(ticks_positions_of(scalar)),
            )
        end
    end
    @assert isapprox(axis_fields[:range], [0.5, last(position_per_entry) + 0.5])  # NOJET
    add_pixel_patch!(
        pixel_patches;
        path = "$(axis).range",
        scalar = name,
        base = [0.5, last(positions_base) + 0.5],
        rate = [0.0, last(positions_rate)],
    )

    # The shape of each gap spans the boundaries of the gap's blank entry.
    along_reference = plotly_axis(axis_letter, axis_index; short = true)
    across_letter = axis_letter == "x" ? "y" : "x"
    blank_indices = findall(==(0), padded_order)
    boundaries_base, boundaries_rate = boundaries_coefficients
    across_base, across_rate = across_coefficients
    n_gaps = 0
    for (shape_index, shape) in enumerate(get(layout, :shapes, Dict{String, Any}[])::Vector{Dict{String, Any}})
        if get(shape, "$(axis_letter)ref", nothing) == along_reference
            n_gaps += 1
            blank_index = blank_indices[n_gaps]
            for (end_index, end_name) in enumerate(("0", "1"))
                add_pixel_patch!(
                    pixel_patches;
                    path = "shapes[$(shape_index - 1)].$(axis_letter)$(end_name)",
                    scalar = name,
                    base = boundaries_base[blank_index + end_index - 1],
                    rate = boundaries_rate[blank_index + end_index - 1],
                )
                add_pixel_patch!(
                    pixel_patches;
                    path = "shapes[$(shape_index - 1)].$(across_letter)$(end_name)",
                    scalar = across_scalar,
                    base = across_base[end_index],
                    rate = across_rate[end_index],
                )
            end
        end
    end
    @assert n_gaps == length(blank_indices)
    return nothing
end

# Add to the `pixel_patches` how `SOME_GRAPHS_SCRIPT` moves the ticks of the `axis` of the `layout`, if it has any, when
# the scalar of the `name` changes. The `ticks_values_of` a value of the scalar are where the ticks are then.
function add_ticks_pixel_patch!(
    pixel_patches::PixelPatches;
    layout::Layout,
    axis::AbstractString,
    name::AbstractString,
    ticks_values_of::Function,
)::Nothing
    ticks_values = dict_value(layout[Symbol(axis)], :tickvals)
    if ticks_values !== nothing
        base, rate = affine_coefficients(ticks_values_of, 1, 2)
        @assert length(base) == length(ticks_values)
        add_pixel_patch!(pixel_patches; path = "$(axis).tickvals", scalar = name, base, rate)
    end
    return nothing
end

# The order of the columns (or rows) of the heatmap trace: the `order` of the shown entries, with a 0 (a blank column)
# wherever the `gap_per_entry` (see `entries_gaps`) has a gap before an entry.
function padded_order(order::AbstractVector{<:Integer}, gap_per_entry::Maybe{AbstractVector{<:Real}})::Vector{Int32}
    if gap_per_entry === nothing
        return Vector{Int32}(order)
    end
    padded = Int32[]
    for (entry_index, gap) in zip(order, gap_per_entry)
        if gap > 0
            push!(padded, 0)
        end
        push!(padded, entry_index)
    end
    return padded
end

# The boundaries of the columns (or rows) of the heatmap trace, from 0.5: each entry is 1 wide, and a blank column fills
# each gap of the `gap_per_entry` (see `entries_gaps`).
function heatmap_boundaries(n_entries::Integer, gap_per_entry::Maybe{AbstractVector{<:Real}})::Vector{Float32}
    if gap_per_entry === nothing
        return Float32[index + 0.5 for index in 0:n_entries]
    end
    boundaries = Float32[0.5]
    boundary = 0.5
    for gap in gap_per_entry
        if gap > 0
            boundary += gap
            push!(boundaries, boundary)
        end
        boundary += 1
        push!(boundaries, boundary)
    end
    return boundaries
end

# A `matrix` of the entries in the padded orders of the rows and the columns (see `padded_order`), with the `gap_value`
# in each gap cell.
function padded_matrix(
    matrix::AbstractMatrix{T},
    rows_padded_order::AbstractVector{<:Integer},
    columns_padded_order::AbstractVector{<:Integer},
    gap_value::G,
)::AbstractMatrix where {T, G}
    return Union{T, G}[
        row_index == 0 || column_index == 0 ? gap_value : matrix[row_index, column_index] for
        row_index in rows_padded_order, column_index in columns_padded_order
    ]
end

# The type of each element of a binary Plotly array, by the Julia type of the values it holds. plotly.js has no 64-bit
# integers, so `Int64` and `UInt64` values are given by the narrower types if they fit (see `binary_matrix`).
const PLOTLY_DTYPES = Dict{Type, String}(
    Float32 => "f4",
    Float64 => "f8",
    Int8 => "i1",
    UInt8 => "u1",
    Bool => "u1",
    Int16 => "i2",
    UInt16 => "u2",
    Int32 => "i4",
    UInt32 => "u4",
)

# A `matrix` as a binary Plotly array, which is much smaller and faster to read than JSON numbers. The bytes are the
# elements column by column, so the `shape` is the columns by the rows, as JSON nests a Julia matrix. A missing element
# (a gap) is `NaN`, or 0 in a matrix of integers.
function binary_matrix(matrix::AbstractMatrix)::Dict{String, String}
    element_type = nonmissingtype(eltype(matrix))
    if element_type === Int64 || element_type === UInt64
        narrow_type = element_type === Int64 ? Int32 : UInt32
        is_narrow = all(value -> value === missing || typemin(narrow_type) <= value <= typemax(narrow_type), matrix)
        element_type = is_narrow ? narrow_type : Float64
    elseif !haskey(PLOTLY_DTYPES, element_type)
        element_type = Float64
    end
    n_rows, n_columns = size(matrix)
    # A plain `Dict`, since PlotlyBase writes no other dictionary as a JSON object.
    return Dict(
        "dtype" => PLOTLY_DTYPES[element_type],
        "bdata" => base64_elements(element_type, matrix),
        "shape" => "$(n_columns),$(n_rows)",
    )
end

# The elements of the `matrix`, column by column, as values of the type `T` (with the gap value for a missing one),
# encoded in base 64. A function barrier for `T`, which is chosen at run time.
function base64_elements(::Type{T}, matrix::AbstractMatrix)::String where {T <: Real}
    gap = T <: AbstractFloat ? T(NaN) : zero(T)
    elements = T[value === missing ? gap : T(value) for value in vec(matrix)]
    return Base64.base64encode(reinterpret(UInt8, elements))
end

# The `hovers` of the entries of one side (if any) in its padded order, an empty hover for each gap.
function padded_hovers(
    hovers::Maybe{AbstractVector{<:AbstractString}},
    padded_order::AbstractVector{<:Integer},
)::Maybe{Vector{String}}
    if hovers === nothing
        return nothing
    end
    return String[index == 0 ? "" : hovers[index] for index in padded_order]
end

# What a scripted heatmap trace holds for `SOME_GRAPHS_SCRIPT` to build the hovers of its cells, in the padded orders of
# the rows and the columns, and the template of the fallback hover, which shows the value of the colors matrix (if it is
# a line of the hovers). This is `nothing` if the cells have no hovers at all.
function heatmap_scripted_hovers(
    graph::HeatmapGraph;
    rows_padded_order::AbstractVector{<:Integer},
    columns_padded_order::AbstractVector{<:Integer},
    rows_hovers::Maybe{AbstractVector{<:AbstractString}},
    columns_hovers::Maybe{AbstractVector{<:AbstractString}},
)::Maybe{@NamedTuple{meta::Dict{String, Any}, fallback_template::Maybe{String}}}
    hover_lines = graph.data.cells.hover_lines
    if rows_hovers === nothing && columns_hovers === nothing && isempty(hover_lines)
        return nothing
    end

    scale = graph.configuration.entries.colors.scale
    fallback_template = nothing
    cells = Dict{String, Any}[]
    for line in hover_lines
        if line isa AbstractMatrix
            push!(cells, Dict{String, Any}("texts" => padded_matrix(line, rows_padded_order, columns_padded_order, "")))
        elseif line.values === graph.data.entries.matrix
            push!(
                cells,
                Dict{String, Any}(
                    Pair{String, Any}["z" => true, "title" => line.title, "format" => hover_values_javascript(line)],
                ),
            )
            if fallback_template === nothing
                title_prefix = line.title === nothing ? "" : "$(line.title): "
                fallback_template = title_prefix * scaled_value_template(line, scale) * "<extra></extra>"
            end
        else
            push!(
                cells,
                Dict{String, Any}(
                    Pair{String, Any}[
                        "values" => binary_matrix(
                            padded_matrix(line.values, rows_padded_order, columns_padded_order, missing),
                        ),
                        "title" => line.title,
                        "format" => hover_values_javascript(line),
                    ],
                ),
            )
        end
    end

    log_base = scale.log_base === Log2Base ? 2 : scale.log_base === Log10Base ? 10 : nothing
    hovers = Dict{String, Any}(
        Pair{String, Any}[
            "rows" => padded_hovers(rows_hovers, rows_padded_order),
            "columns" => padded_hovers(columns_hovers, columns_padded_order),
            "cells" => cells,
            "z_scale" => Dict{String, Any}(
                Pair{String, Any}[
                    "log_base" => log_base,
                    "regularization" => scale.log_regularization,
                    "percent" => scale.percent,
                ],
            ),
        ],
    )
    return (; meta = Dict{String, Any}(SOME_GRAPHS_HOVERS_KEY => hovers), fallback_template)
end

# The JavaScript source of the format of a hover `line` of values. Without a `hover_format`, this is the default for
# floating point values, and plain printing for any other values (as `DEFAULT_HOVER_FORMAT` shows them).
function hover_values_javascript(line::MatrixHoverValues)::String
    if line.hover_format !== nothing
        return line.hover_format.javascript
    elseif line.values isa AbstractArray{<:AbstractFloat}
        return DEFAULT_HOVER_FORMAT.javascript
    else
        return "(value) => String(value)"
    end
end

# The Plotly template of the value of the colors matrix, as `z` holds it (scaled by the colors `scale`).
function scaled_value_template(line::MatrixHoverValues, scale::ScaleConfiguration)::String
    if line.hover_format !== nothing
        return replace(line.hover_format.plotly, "%{value" => "%{z")
    elseif scale.log_base === Log2Base
        return "<sub>2</sub>%{z:.2f}"
    elseif scale.log_base === Log10Base
        return "<sub>10</sub>%{z:.2f}"
    elseif scale.percent
        return replace(DEFAULT_HOVER_FORMAT.plotly, "%{value" => "%{z") * "%"
    elseif line.values isa AbstractArray{<:AbstractFloat}
        return replace(DEFAULT_HOVER_FORMAT.plotly, "%{value" => "%{z")
    else
        return "%{z}"
    end
end

# The hovers of the heatmap trace, in the padded orders of the rows and the columns (see `padded_order`), each combining
# the hovers of its cell, its row and its column (given in the order of the data); a gap cell has an empty hover.
function expand_hovers(;
    rows_padded_order::AbstractVector{<:Integer},
    columns_padded_order::AbstractVector{<:Integer},
    rows_hovers::Maybe{AbstractVector{<:AbstractString}},
    columns_hovers::Maybe{AbstractVector{<:AbstractString}},
    entries_hovers::Maybe{AbstractMatrix{<:AbstractString}},
)::Maybe{AbstractMatrix{<:AbstractString}}
    if columns_hovers === nothing && rows_hovers === nothing && entries_hovers === nothing
        return nothing
    end

    expanded_hovers = Matrix{AbstractString}(undef, length(rows_padded_order), length(columns_padded_order))
    expanded_hovers .= ""

    for (column_position, column_index) in enumerate(columns_padded_order)
        if column_index == 0
            continue
        end
        if columns_hovers !== nothing
            column_hover = columns_hovers[column_index]
        else
            column_hover = ""
        end

        for (row_position, row_index) in enumerate(rows_padded_order)
            if row_index == 0
                continue
            end
            text = String[]
            if entries_hovers !== nothing
                entry_hover = entries_hovers[row_index, column_index]
                if !isempty(entry_hover)
                    push!(text, entry_hover)
                end
            end

            if rows_hovers !== nothing
                row_hover = rows_hovers[row_index]
                if !isempty(row_hover)
                    push!(text, row_hover)
                end
            end

            if !isempty(column_hover)
                push!(text, column_hover)
            end

            expanded_hovers[row_position, column_position] = join(text, "<br>")
        end
    end

    return expanded_hovers
end

# The data of a side, moved to the other side of the graph (that is, with its `arrange_by` matrix transposed).
function flipped_side_data(side::HeatmapSideData)::HeatmapSideData
    arrangement = side.arrangement
    return HeatmapSideData(;
        entities = side.entities,
        arrangement = ArrangementData(;
            hclust = arrangement.hclust,
            groups = arrangement.groups,
            subgroups = arrangement.subgroups,
            order_by = arrangement.order_by,
            arrange_by = arrangement.arrange_by === nothing ? nothing : transpose(arrangement.arrange_by),
        ),
        annotations = side.annotations,
        annotations_order = side.annotations_order,
    )
end

# A cells' hover `line` with its rows and columns swapped, as a zero-copy view (`transpose` for numbers,
# `PermutedDimsArray` for anything else).
function flipped_hover_line(line::AbstractMatrix{<:AbstractString})::AbstractMatrix{<:AbstractString}
    return PermutedDimsArray(line, (2, 1))
end

function flipped_hover_line(line::MatrixHoverValues)::MatrixHoverValues
    values = line.values
    flipped_values = values isa AbstractMatrix{<:Real} ? transpose(values) : PermutedDimsArray(values, (2, 1))
    return MatrixHoverValues(; values = flipped_values, title = line.title, hover_format = line.hover_format)
end

function Common.flip_graph_axes(graph::HeatmapGraph)::HeatmapGraph
    entries = graph.data.entries
    cells = graph.data.cells
    return HeatmapGraph(
        HeatmapGraphData(;
            figure_title = graph.data.figure_title,
            entries = MatrixValuesData(;
                matrix = entries.matrix === nothing ? nothing : transpose(entries.matrix),
                title = entries.title,
            ),
            cells = MatrixEntitiesData(;
                hover_lines = MatrixHoverLine[flipped_hover_line(line) for line in cells.hover_lines],
            ),
            rows = flipped_side_data(graph.data.columns),
            columns = flipped_side_data(graph.data.rows),
        ),
        HeatmapGraphConfiguration(;
            figure = graph.configuration.figure,
            entries = graph.configuration.entries,
            rows = graph.configuration.columns,
            columns = graph.configuration.rows,
            origin = graph.configuration.origin,
        ),
    )
end

function Common.flip_graph_axes!(graph::HeatmapGraph)::HeatmapGraph
    data = graph.data
    data.entries.matrix = data.entries.matrix === nothing ? nothing : transpose(data.entries.matrix)
    data.cells.hover_lines = MatrixHoverLine[flipped_hover_line(line) for line in data.cells.hover_lines]
    data.rows, data.columns = data.columns, data.rows
    for side in (data.rows, data.columns)
        arrangement = side.arrangement
        if arrangement.arrange_by !== nothing
            arrangement.arrange_by = transpose(arrangement.arrange_by)
        end
    end

    configuration = graph.configuration
    configuration.rows, configuration.columns = configuration.columns, configuration.rows

    return graph
end

end
