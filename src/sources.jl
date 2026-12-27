"""
Write data into graph objects. This module defines the terms below, and the methods of the kind-neutral puts, gets,
copies and visits, whose fronts are in [`SomeGraphsSchema`](@ref SomeGraphs.SomeGraphsSchema). The rules here apply to
every package whose code writes graph objects.

# Terms

  - A *graph object* holds the `data` and the `configuration` of one graph (see [`Graph`](@ref)).
  - A *view* is a named role of a graph kind, such as the X coordinates of the points, or the entries of a heatmap. Its
    accessor (e.g. [`x_axis_vector_fields`](@ref)) returns its fields: a data half and a configuration half.
  - A *sink* is one struct that data is written into. A *leaf* holds the values themselves (e.g. a
    [`VectorTitledData`](@ref)). A *container* (a view, or one of its halves) holds leaves.
  - A *kind* is a type of data source. A *data source* is one data object of a kind (e.g. a daf). The kinds are defined
    in other packages.
  - A *get* reads a data source. It returns data in hand and writes nothing.
  - A *put* writes data in hand into sinks. It never reads a data source. The puts here are kind-neutral (e.g.
    [`put_vector_data!`](@ref)). A configuration put may also take data in hand, when how to show the values depends
    on them.
  - A *fill* is a get, then a put.
  - A *copy* writes a view of one graph object from a view of another. The copies here are [`copy_entities!`](@ref),
    [`copy_arrangement!`](@ref), [`copy_annotations!`](@ref), [`copy_configuration!`](@ref) and [`copy_side!`](@ref).
  - An analysis graph has one kind-neutral *constructor*. It takes data in hand and makes the whole graph object. Each
    kind has a *builder* for it. The builder runs the kind's gets, then calls the constructor.

# Views and sinks

The fields of a view are the graph object's own structs. Writing them writes the graph object.

A put takes [`Sinks`](@ref): one sink, or a tuple or vector of them. So one set of data can feed several views. A put
writes only the leaves of the half it writes, and ignores the rest.

Some leaves are shared by several views. For example, all the roles of the points share their entities, and each role
may add a line to their hovers. A put reaches each leaf once, however many of its sinks reach it (see
[`visit_data_sinks`](@ref)). [`add_hovers!`](@ref) appends a line instead of replacing the hovers.

Some views are of one entry of a vector of structs: a series of bars, a line, a distribution, an annotation.
[`add_series!`](@ref) and its siblings append such an entry, and return the index which the entry's accessors take.

The method of a put which walks the sinks takes every `Sinks` but the leaves it writes:
`Union{AnyContainer, ConfigurationLeaf, Tuple, AbstractVector}` when writing data, and the mirror when writing
configuration. It has a method per leaf it writes, and one explicit no-op method for the leaves it ignores, so a leaf it
says nothing about is a `MethodError`. A put writing data has one more method, for the leaves of the other shape (a
matrix leaf for a put of a value per entity, and a vector leaf for a put of a value per matrix entry). It raises an
`ArgumentError` (see [`matrix_sink_error`](@ref) and [`vector_sink_error`](@ref)), since such a sink has no place for
the data. Taking `Sinks` in the walking method would match a leaf too, and walking it calls the same method again,
forever.

# The same arrays for the same data

A put stores the arrays it is given as they are. So two graph objects built from the same arrays share them.
[`reuse_placement!`](@ref SomeGraphs.Heatmaps.reuse_placement!) compares the data of two graph objects by identity
(`===`), not by value. So a get should return the same array object for the same data, and a new one only when the data
changed. Then building a graph object again after a change of looks only gives one which shares the old one's arrays.

A graph object doesn't own its arrays. Changing an array in place isn't noticed, so write a new array instead.

A put of entities or of an arrangement, and a copy, write new structs, which share the arrays of the source's.
[`add_hovers!`](@ref) with a `title` makes a new array of the titled hovers.
"""
module Sources

export add_hovers!
export matrix_sink_error
export vector_sink_error

using ..SomeGraphsSchema

import Clustering.Hclust
import TanayLabUtilities
import ..Common.clone_part_sharing_data
import ..Common.hover_line_entries
import ..Common.is_graph_part_visited
import ..Common.visit_graph_fields
import ..Common.visit_graph_parts
import ..Heatmaps.reset_placement!
import ..SomeGraphsSchema.copy_annotations_body!
import ..SomeGraphsSchema.copy_arrangement_body!
import ..SomeGraphsSchema.copy_configuration_body!
import ..SomeGraphsSchema.copy_entities_body!
import ..SomeGraphsSchema.copy_side_body!
import ..SomeGraphsSchema.get_matrix_names_data_body
import ..SomeGraphsSchema.get_vector_names_data_body
import ..SomeGraphsSchema.put_arrangement_data_body!
import ..SomeGraphsSchema.put_entities_data_body!
import ..SomeGraphsSchema.put_matrix_data_body!
import ..SomeGraphsSchema.put_matrix_names_data_body!
import ..SomeGraphsSchema.put_placement_body!
import ..SomeGraphsSchema.put_vector_data_body!
import ..SomeGraphsSchema.put_vector_mask_data_body!
import ..SomeGraphsSchema.put_vector_names_data_body!
import ..SomeGraphsSchema.put_vector_order_data_body!
import ..SomeGraphsSchema.put_vector_tree_data_body!
import ..SomeGraphsSchema.visit_configuration_sinks_body
import ..SomeGraphsSchema.visit_data_sinks_body
import ..SomeGraphsSchema.visit_graph_parts_body
import ..Validations.Maybe

"""
    add_hovers!(
        entities::VectorEntitiesData,
        hovers::AbstractVector{<:AbstractString};
        [title::Maybe{AbstractString} = nothing]
    )::Nothing
    add_hovers!(
        entities::MatrixEntitiesData,
        hovers::AbstractMatrix{<:AbstractString};
        [title::Maybe{AbstractString} = nothing]
    )::Nothing

Add a line to the hover of each of the `entities`: the `hovers` entry of the entity (a vector for
[`VectorEntitiesData`](@ref), a matrix for [`MatrixEntitiesData`](@ref)), prefixed by the `title` (if any) as
`title: hover`. How the lines become the hover of an entity is described in [`VectorEntitiesData`](@ref). All the
`hovers` given to the same entities must be of the same size.
"""
function add_hovers!(
    entities::VectorEntitiesData,
    hovers::AbstractVector{<:AbstractString};
    title::Maybe{AbstractString} = nothing,
)::Nothing
    add_hover_line!(entities, VectorHoverTexts(titled_hovers(hovers, title)))
    return nothing
end

function add_hovers!(
    entities::MatrixEntitiesData,
    hovers::AbstractMatrix{<:AbstractString};
    title::Maybe{AbstractString} = nothing,
)::Nothing
    add_hover_line!(entities, MatrixHoverTexts(titled_hovers(hovers, title)))
    return nothing
end

# The `hovers` prefixed by the `title` (if any) as `title: hover`.
function titled_hovers(
    hovers::AbstractArray{<:AbstractString},
    title::Maybe{AbstractString},
)::AbstractArray{<:AbstractString}
    if title === nothing
        return hovers
    else
        return "$(title): " .* hovers
    end
end

# Add a hover `line` to the `entities`, after checking it has the size of their existing lines.
function add_hover_line!(entities::VectorEntitiesData, line::VectorHoverLine)::Nothing
    check_hover_line_size(entities.hover_lines, line)
    push!(entities.hover_lines, line)
    return nothing
end

function add_hover_line!(entities::MatrixEntitiesData, line::MatrixHoverLine)::Nothing
    check_hover_line_size(entities.hover_lines, line)
    push!(entities.hover_lines, line)
    return nothing
end

# Check that an added hover `line` has the size of the existing `hover_lines` (if any).
function check_hover_line_size(
    hover_lines::Union{AbstractVector{<:VectorHoverLine}, AbstractVector{<:MatrixHoverLine}},
    line::Union{VectorHoverLine, MatrixHoverLine},
)::Nothing
    if !isempty(hover_lines)
        existing_entries = hover_line_entries(hover_lines[1])
        added_entries = hover_line_entries(line)
        if !Core.invokelatest(is_same_size, existing_entries, added_entries)::Bool
            throw(
                ArgumentError(
                    "invalid size of added hovers: $(size(added_entries))\n" *
                    "is different from size of existing hovers: $(size(existing_entries))",
                ),
            )
        end
    end
    return nothing
end

# Whether two arrays have the same size. A function barrier for their types.
function is_same_size(first::AbstractArray, second::AbstractArray)::Bool
    return size(first) == size(second)
end

# The entries of a hover line.
function hover_line_entries(line::Union{VectorHoverTexts, MatrixHoverTexts})::AbstractArray
    return line.texts
end

function hover_line_entries(line::Union{VectorHoverValues, MatrixHoverValues})::AbstractArray
    return line.values
end

Base.@nospecializeinfer function visit_graph_parts(
    visitor::Function,
    @nospecialize(part::Union{VectorDataFields, AxisConfigurationFields, VectorFields, MatrixFields}),
    visited::Base.IdSet,
)::Nothing
    visit_graph_fields(visitor, part, visited)
    return nothing
end

# A matrix is walked into its entries only (see `visit_data_sinks`).
function visit_graph_parts(visitor::Function, part::MatrixDataFields, visited::Base.IdSet)::Nothing
    if !is_graph_part_visited(part, visited)
        visitor(part)
        visit_graph_parts(visitor, part.values, visited)
        visit_graph_parts(visitor, part.entities, visited)
    end
    return nothing
end

# A function is compiled once for all the kinds of configuration halves. Only no-op methods take one directly.
function TanayLabUtilities.Types.is_unspecialized_type(::Type{<:AbstractConfigurationFields})::Bool
    return true
end

# The `scale` is the one in the `sizes`, so the `sizes` are all that is visited.
function visit_graph_parts(visitor::Function, part::SizesConfigurationFields, visited::Base.IdSet)::Nothing
    if !is_graph_part_visited(part, visited)
        visitor(part)
        visit_graph_parts(visitor, part.sizes, visited)
    end
    return nothing
end

# The `scale` is the one in the `colors`, so the `colors` are all that is visited.
Base.@nospecializeinfer function visit_graph_parts(
    visitor::Function,
    @nospecialize(part::Union{ColorsConfigurationFields, MatrixConfigurationFields}),
    visited::Base.IdSet,
)::Nothing
    # `is_graph_part_visited` specializes on the part, so the workload compiles its check for each kind of part.
    if !is_graph_part_visited(part, visited)  # NOFLOSS
        visitor(part)
        visit_graph_parts(visitor, part.colors, visited)
    end
    return nothing
end

# As a sink, a side reaches the entities and the arrangement of the side. It doesn't reach the annotations. Each
# annotation is a role of its own, reached through its own view (e.g. `rows_annotations_colors_vector_fields`), so a
# source given the side doesn't write into all of them. The side holds the whole graph, so only its entities and
# arrangement are visited, not its fields.
function visit_graph_parts(visitor::Function, part::HeatmapSide, visited::Base.IdSet)::Nothing
    if !is_graph_part_visited(part, visited)
        visitor(part)
        data = side_data(part)
        visit_graph_parts(visitor, data.entities, visited)
        visit_graph_parts(visitor, data.arrangement, visited)
    end
    return nothing
end

Base.@nospecializeinfer function visit_graph_parts_body(
    visitor::Function,
    @nospecialize(target::Union{Sinks, Graph}),
)::Nothing
    visited = Base.IdSet{Any}()
    for part in sinks_collection(target)
        visit_graph_parts(visitor, part, visited)
    end
    return nothing
end

Base.@nospecializeinfer function visit_data_sinks_body(visitor::Function, @nospecialize(sinks::Sinks))::Nothing
    visit_sinks_leaves(visitor, DataLeaf, sinks)
    return nothing
end

Base.@nospecializeinfer function visit_configuration_sinks_body(visitor::Function, @nospecialize(sinks::Sinks))::Nothing
    visit_sinks_leaves(visitor, ConfigurationLeaf, sinks)
    return nothing
end

# Call the `visitor` on each struct of the `Leaf` type which the `sinks` reach. The type is static, so that the
# `visitor` is seen to be called only with the leaves it handles.
Base.@nospecializeinfer function visit_sinks_leaves(
    visitor::Function,
    ::Type{Leaf},
    @nospecialize(sinks::Sinks),
)::Nothing where {Leaf}
    visit_graph_parts(sinks) do part
        if part isa Leaf
            visitor(part)
        end
        return nothing
    end
    return nothing
end

"""
    matrix_sink_error(leaf::MatrixDataLeaf)::ArgumentError

The error of giving a matrix sink to a put of a value per entity. The entries and cells of a matrix have
no such value. Such a put raises it for the matrix `leaf` (see [`Sources`](@ref SomeGraphs.Sources)).
"""
function matrix_sink_error(leaf::MatrixDataLeaf)::ArgumentError
    return ArgumentError("can't put a value per entity into a matrix sink: $(typeof(leaf))")
end

"""
    vector_sink_error(leaf::VectorDataLeaf)::ArgumentError

The error of giving a vector sink to a put of a value per entry of a matrix. A vector has no such value.
Such a put raises it for the vector `leaf` (see [`Sources`](@ref SomeGraphs.Sources)).
"""
function vector_sink_error(leaf::VectorDataLeaf)::ArgumentError
    return ArgumentError("can't put a value per matrix entry into a vector sink: $(typeof(leaf))")
end

# Check that the `value_per_entry` of a put of vector data aren't Booleans, which a caller puts as strings.
function check_not_booleans(value_per_entry::AbstractVector)::Nothing
    if eltype(value_per_entry) <: Bool
        throw(ArgumentError("can't put Booleans as vector data (put them as strings)"))
    end
    return nothing
end

Base.@nospecializeinfer function put_vector_data_body!(
    @nospecialize(sinks::Union{AnyContainer, ConfigurationLeaf, Tuple, AbstractVector}),
    value_per_entry::Union{AbstractVector{<:Real}, AbstractVector{<:AbstractString}};
    title::Maybe{AbstractString} = nothing,
    hover_format::Maybe{HoverFormat} = nothing,
    is_hovered::Bool = true,
    hover_title::Maybe{AbstractString} = title,
)::Nothing
    check_not_booleans(value_per_entry)
    visit_data_sinks(sinks) do sink
        return put_vector_data_body!(sink, value_per_entry; title, hover_format, is_hovered, hover_title)
    end
    return nothing
end

function put_vector_data_body!(
    values::VectorTitledData,
    value_per_entry::Union{AbstractVector{<:Real}, AbstractVector{<:AbstractString}};
    title::Maybe{AbstractString} = nothing,
    hover_format::Maybe{HoverFormat} = nothing,  # NOLINT
    is_hovered::Bool = true,  # NOLINT
    hover_title::Maybe{AbstractString} = title,  # NOLINT
)::Nothing
    check_not_booleans(value_per_entry)
    values.vector = value_per_entry
    values.title = title
    return nothing
end

# The values of a data-only view have no title, so the `title` of a put only titles the hover line of the entities.
function put_vector_data_body!(
    values::VectorOnlyData,
    value_per_entry::Union{AbstractVector{<:Real}, AbstractVector{<:AbstractString}};
    title::Maybe{AbstractString} = nothing,
    hover_format::Maybe{HoverFormat} = nothing,  # NOLINT
    is_hovered::Bool = true,  # NOLINT
    hover_title::Maybe{AbstractString} = title,  # NOLINT
)::Nothing
    check_not_booleans(value_per_entry)
    values.vector = value_per_entry
    return nothing
end

function put_vector_data_body!(
    entities::VectorEntitiesData,
    value_per_entry::Union{AbstractVector{<:Real}, AbstractVector{<:AbstractString}};
    title::Maybe{AbstractString} = nothing,
    hover_format::Maybe{HoverFormat} = nothing,
    is_hovered::Bool = true,
    hover_title::Maybe{AbstractString} = title,
)::Nothing
    check_not_booleans(value_per_entry)
    if is_hovered
        hover_line = VectorHoverValues(; values = value_per_entry, title = hover_title, hover_format)  # NOJET
        add_hover_line!(entities, hover_line)
    end
    return nothing
end

# The arrangement of a heatmap side is reached through its own views (the groups, the subgroups), not by a value of a
# role.
function put_vector_data_body!(
    ::ArrangementData,
    ::Union{AbstractVector{<:Real}, AbstractVector{<:AbstractString}};
    title::Maybe{AbstractString} = nothing,
    hover_format::Maybe{HoverFormat} = nothing,  # NOLINT
    is_hovered::Bool = true,  # NOLINT
    hover_title::Maybe{AbstractString} = title,  # NOLINT
)::Nothing
    return nothing
end

function put_vector_data_body!(
    leaf::MatrixDataLeaf,
    ::Union{AbstractVector{<:Real}, AbstractVector{<:AbstractString}};
    title::Maybe{AbstractString} = nothing,
    hover_format::Maybe{HoverFormat} = nothing,  # NOLINT
    is_hovered::Bool = true,  # NOLINT
    hover_title::Maybe{AbstractString} = title,  # NOLINT
)::Nothing
    return throw(matrix_sink_error(leaf))
end

Base.@nospecializeinfer function put_vector_names_data_body!(
    @nospecialize(sinks::Union{AnyContainer, ConfigurationLeaf, Tuple, AbstractVector}),
    name_per_entry::AbstractVector{<:AbstractString},
)::Nothing
    visit_data_sinks(sinks) do sink
        return put_vector_names_data_body!(sink, name_per_entry)
    end
    return nothing
end

# Entities which already have names keep them, so the values written so far stay under their names.
function put_vector_names_data_body!(
    entities::VectorEntitiesData,
    name_per_entry::AbstractVector{<:AbstractString},
)::Nothing
    names = entities.names
    if names !== nothing && !is_same_names(names, name_per_entry)
        throw(ArgumentError("the entities already have other names"))
    end
    entities.names = name_per_entry
    return nothing
end

# Whether the `name_per_entry` are the `other_name_per_entry`, in the same order. A loop compares them, since `==` of
# two vectors goes through code which JET can't follow when one is a `CategoricalVector`.
function is_same_names(
    name_per_entry::AbstractVector{<:AbstractString},
    other_name_per_entry::AbstractVector{<:AbstractString},
)::Bool
    n_entries = length(name_per_entry)
    if length(other_name_per_entry) != n_entries
        return false
    end
    for entry_index in 1:n_entries
        if name_per_entry[entry_index] != other_name_per_entry[entry_index]
            return false
        end
    end
    return true
end

# A name identifies an entity, so it belongs to the entities rather than to any one role's values or to the arrangement.
function put_vector_names_data_body!(
    ::Union{VectorTitledData, VectorOnlyData, ArrangementData},
    ::AbstractVector{<:AbstractString},
)::Nothing
    return nothing
end

function put_vector_names_data_body!(leaf::MatrixDataLeaf, ::AbstractVector{<:AbstractString})::Nothing
    return throw(matrix_sink_error(leaf))
end

Base.@nospecializeinfer function get_vector_names_data_body(
    @nospecialize(sinks::Union{AnyContainer, ConfigurationLeaf, Tuple, AbstractVector}),
)::Maybe{AbstractVector{<:AbstractString}}
    name_per_entry_per_leaf = Maybe{AbstractVector{<:AbstractString}}[]
    visit_data_sinks(sinks) do sink
        push!(name_per_entry_per_leaf, get_vector_names_data_body(sink))
        return nothing
    end
    name_per_entry = nothing
    for leaf_name_per_entry in name_per_entry_per_leaf
        name_per_entry = merged_names(name_per_entry, leaf_name_per_entry)
    end
    return name_per_entry
end

function get_vector_names_data_body(entities::VectorEntitiesData)::Maybe{AbstractVector{<:AbstractString}}
    return entities.names
end

# Only the entities hold names. A matrix sink holds none for a vector, and a put of a vector rejects it.
function get_vector_names_data_body(::Union{VectorTitledData, VectorOnlyData, ArrangementData, MatrixDataLeaf})::Nothing
    return nothing
end

# The names of the entities reached by several sinks must agree. Entities with no names don't count.
function merged_names(
    name_per_entry::Maybe{AbstractVector{<:AbstractString}},
    other_name_per_entry::Maybe{AbstractVector{<:AbstractString}},
)::Maybe{AbstractVector{<:AbstractString}}
    if name_per_entry === nothing
        return other_name_per_entry
    elseif other_name_per_entry === nothing || other_name_per_entry == name_per_entry
        return name_per_entry
    else
        throw(ArgumentError("the sinks have entities with different names"))
    end
end

Base.@nospecializeinfer function put_vector_mask_data_body!(
    @nospecialize(sinks::Union{AnyContainer, ConfigurationLeaf, Tuple, AbstractVector}),
    is_shown_per_entry::AbstractVector{<:Bool},
)::Nothing
    visit_data_sinks(sinks) do sink
        return put_vector_mask_data_body!(sink, is_shown_per_entry)
    end
    return nothing
end

function put_vector_mask_data_body!(entities::VectorEntitiesData, is_shown_per_entry::AbstractVector{<:Bool})::Nothing
    entities.mask = is_shown_per_entry
    return nothing
end

# A mask hides an entity, so it belongs to the entities rather than to any one role's values or to the arrangement.
function put_vector_mask_data_body!(
    ::Union{VectorTitledData, VectorOnlyData, ArrangementData},
    ::AbstractVector{<:Bool},
)::Nothing
    return nothing
end

function put_vector_mask_data_body!(leaf::MatrixDataLeaf, ::AbstractVector{<:Bool})::Nothing
    return throw(matrix_sink_error(leaf))
end

Base.@nospecializeinfer function put_vector_order_data_body!(
    @nospecialize(sinks::Union{AnyContainer, ConfigurationLeaf, Tuple, AbstractVector}),
    order::AbstractVector{<:Integer},
)::Nothing
    visit_data_sinks(sinks) do sink
        return put_vector_order_data_body!(sink, order)
    end
    return nothing
end

function put_vector_order_data_body!(entities::VectorEntitiesData, order::AbstractVector{<:Integer})::Nothing
    entities.order = order
    return nothing
end

# An order belongs to the entities rather than to any one role's values. It is not one of the other inputs to arranging
# a heatmap side, which are what the arrangement holds.
function put_vector_order_data_body!(
    ::Union{VectorTitledData, VectorOnlyData, ArrangementData},
    ::AbstractVector{<:Integer},
)::Nothing
    return nothing
end

function put_vector_order_data_body!(leaf::MatrixDataLeaf, ::AbstractVector{<:Integer})::Nothing
    return throw(matrix_sink_error(leaf))
end

Base.@nospecializeinfer function put_matrix_data_body!(
    @nospecialize(sinks::Union{AnyContainer, ConfigurationLeaf, Tuple, AbstractVector}),
    value_per_row_per_column::AbstractMatrix{<:Real};
    title::Maybe{AbstractString} = nothing,
    hover_format::Maybe{HoverFormat} = nothing,
    hover_title::Maybe{AbstractString} = title,
)::Nothing
    visit_data_sinks(sinks) do sink
        return put_matrix_data_body!(sink, value_per_row_per_column; title, hover_format, hover_title)
    end
    return nothing
end

function put_matrix_data_body!(
    values::MatrixTitledData,
    value_per_row_per_column::AbstractMatrix{<:Real};
    title::Maybe{AbstractString} = nothing,
    hover_format::Maybe{HoverFormat} = nothing,  # NOLINT
    hover_title::Maybe{AbstractString} = title,  # NOLINT
)::Nothing
    values.matrix = value_per_row_per_column
    values.title = title
    return nothing
end

function put_matrix_data_body!(
    entities::MatrixEntitiesData,
    value_per_row_per_column::AbstractMatrix{<:Real};
    title::Maybe{AbstractString} = nothing,
    hover_format::Maybe{HoverFormat} = nothing,
    hover_title::Maybe{AbstractString} = title,
)::Nothing
    add_hover_line!(entities, MatrixHoverValues(; values = value_per_row_per_column, title = hover_title, hover_format))
    return nothing
end

function put_matrix_data_body!(
    leaf::VectorDataLeaf,
    ::AbstractMatrix{<:Real};
    title::Maybe{AbstractString} = nothing,
    hover_format::Maybe{HoverFormat} = nothing,  # NOLINT
    hover_title::Maybe{AbstractString} = title,  # NOLINT
)::Nothing
    return throw(vector_sink_error(leaf))
end

function put_matrix_names_data_body!(
    sinks::Union{Tuple, AbstractVector};
    name_per_row::AbstractVector{<:AbstractString},
    name_per_column::AbstractVector{<:AbstractString},
)::Nothing
    for sink in sinks
        put_matrix_names_data_body!(sink; name_per_row, name_per_column)
    end
    return nothing
end

function put_matrix_names_data_body!(
    fields::MatrixFields;
    name_per_row::AbstractVector{<:AbstractString},
    name_per_column::AbstractVector{<:AbstractString},
)::Nothing
    put_matrix_names_data_body!(fields.data; name_per_row, name_per_column)
    return nothing
end

function put_matrix_names_data_body!(
    data_fields::MatrixDataFields;
    name_per_row::AbstractVector{<:AbstractString},
    name_per_column::AbstractVector{<:AbstractString},
)::Nothing
    put_vector_names_data_body!(data_fields.rows_entities, name_per_row)
    put_vector_names_data_body!(data_fields.columns_entities, name_per_column)
    return nothing
end

# A configuration has no rows or columns to name, and the entries or cells of a matrix hold no entities of either.
Base.@nospecializeinfer function put_matrix_names_data_body!(
    @nospecialize(_sink::Union{AbstractConfigurationFields, ConfigurationLeaf, MatrixDataLeaf});  # NOLINT
    name_per_row::AbstractVector{<:AbstractString},  # NOLINT
    name_per_column::AbstractVector{<:AbstractString},  # NOLINT
)::Nothing
    return nothing
end

# A vector sink is admitted by `MatrixDataSinks` since it is a container, but it has no rows or columns to name.
function put_matrix_names_data_body!(
    sinks::Union{VectorFields, VectorDataFields, HeatmapSide};
    name_per_row::AbstractVector{<:AbstractString},  # NOLINT
    name_per_column::AbstractVector{<:AbstractString},  # NOLINT
)::Nothing
    return throw(ArgumentError("can't name the rows and columns of a vector sink: $(typeof(sinks))"))
end

function get_matrix_names_data_body(sinks::Union{Tuple, AbstractVector})::MatrixNames
    name_per_row = nothing
    name_per_column = nothing
    for sink in sinks
        sink_names = get_matrix_names_data_body(sink)
        name_per_row = merged_names(name_per_row, sink_names.name_per_row)
        name_per_column = merged_names(name_per_column, sink_names.name_per_column)
    end
    return (; name_per_row, name_per_column)
end

function get_matrix_names_data_body(fields::MatrixFields)::MatrixNames
    return get_matrix_names_data_body(fields.data)
end

function get_matrix_names_data_body(data_fields::MatrixDataFields)::MatrixNames
    return (; name_per_row = data_fields.rows_entities.names, name_per_column = data_fields.columns_entities.names)
end

# A configuration has no rows or columns, and the entries or cells of a matrix hold no names of either.
Base.@nospecializeinfer function get_matrix_names_data_body(
    @nospecialize(_sink::Union{AbstractConfigurationFields, ConfigurationLeaf, MatrixDataLeaf}),  # NOLINT
)::MatrixNames
    return (; name_per_row = nothing, name_per_column = nothing)
end

# A vector sink is admitted by `MatrixDataSinks` since it is a container, but it has no rows or columns.
function get_matrix_names_data_body(sinks::Union{VectorFields, VectorDataFields, HeatmapSide})::MatrixNames
    return throw(ArgumentError("can't get the names of the rows and columns of a vector sink: $(typeof(sinks))"))
end

Base.@nospecializeinfer function put_vector_tree_data_body!(
    @nospecialize(sinks::Union{AnyContainer, ConfigurationLeaf, Tuple, AbstractVector}),
    hclust::Maybe{Hclust},
)::Nothing
    visit_data_sinks(sinks) do sink
        return put_vector_tree_data_body!(sink, hclust)
    end
    reset_sides_placement!(sinks)
    return nothing
end

function put_vector_tree_data_body!(arrangement::ArrangementData, hclust::Maybe{Hclust})::Nothing
    arrangement.hclust = hclust
    return nothing
end

# A tree arranges the entries of a heatmap side, so it belongs to the arrangement rather than to the values of a role or
# to the entities.
function put_vector_tree_data_body!(
    ::Union{VectorTitledData, VectorOnlyData, VectorEntitiesData},
    ::Maybe{Hclust},
)::Nothing
    return nothing
end

function put_vector_tree_data_body!(leaf::MatrixDataLeaf, ::Maybe{Hclust})::Nothing
    return throw(matrix_sink_error(leaf))
end

Base.@nospecializeinfer function put_entities_data_body!(
    @nospecialize(sinks::Union{AnyContainer, ConfigurationLeaf, Tuple, AbstractVector}),
    source::VectorEntitiesData,
)::Nothing
    visit_data_sinks(sinks) do sink
        return put_entities_data_body!(sink, source)
    end
    reset_sides_placement!(sinks)
    return nothing
end

# Each hover line is a new line, which shares the arrays of the source's line.
function put_entities_data_body!(entities::VectorEntitiesData, source::VectorEntitiesData)::Nothing
    entities.names = source.names
    entities.hover_lines = VectorHoverLine[clone_part_sharing_data(line) for line in source.hover_lines]
    entities.mask = source.mask
    entities.order = source.order
    return nothing
end

# The entities are all that is written.
function put_entities_data_body!(
    ::Union{VectorTitledData, VectorOnlyData, ArrangementData},
    ::VectorEntitiesData,
)::Nothing
    return nothing
end

function put_entities_data_body!(leaf::MatrixDataLeaf, ::VectorEntitiesData)::Nothing
    return throw(matrix_sink_error(leaf))
end

Base.@nospecializeinfer function put_arrangement_data_body!(
    @nospecialize(sinks::Union{AnyContainer, ConfigurationLeaf, Tuple, AbstractVector}),
    source::ArrangementData,
)::Nothing
    visit_data_sinks(sinks) do sink
        return put_arrangement_data_body!(sink, source)
    end
    reset_sides_placement!(sinks)
    return nothing
end

# The groups, subgroups and `order_by` values are new structs, which share the arrays of the source's.
function put_arrangement_data_body!(arrangement::ArrangementData, source::ArrangementData)::Nothing
    arrangement.hclust = source.hclust
    arrangement.groups = clone_part_sharing_data(source.groups)
    arrangement.subgroups = clone_part_sharing_data(source.subgroups)
    arrangement.order_by = clone_part_sharing_data(source.order_by)
    arrangement.arrange_by = source.arrange_by
    return nothing
end

# The arrangement is all that is written.
function put_arrangement_data_body!(
    ::Union{VectorTitledData, VectorOnlyData, VectorEntitiesData},
    ::ArrangementData,
)::Nothing
    return nothing
end

function put_arrangement_data_body!(leaf::MatrixDataLeaf, ::ArrangementData)::Nothing
    return throw(matrix_sink_error(leaf))
end

function put_placement_body!(target::HeatmapSide, placement::SidePlacement)::Nothing
    data = side_data(target)
    data.entities.order = placement.order

    arrangement = data.arrangement
    arrangement.hclust = placement.hclust
    arrangement.order_by.vector = nothing
    arrangement.arrange_by = nothing

    configuration = side_configuration(target)
    configuration.tree_source = nothing
    configuration.order_source = nothing
    configuration.linkage = nothing
    configuration.metric = nothing
    if configuration.groups_gap == 0
        arrangement.groups.vector = nothing
    end
    if configuration.subgroups_gap == 0
        arrangement.subgroups.vector = nothing
    end

    reset_side_placement!(target)
    return nothing
end

Base.@nospecializeinfer function copy_entities_body!(;
    @nospecialize(destination::VectorDataSinks),
    source::HeatmapSide,
)::Nothing
    put_entities_data!(destination, side_data(source).entities)
    return nothing
end

Base.@nospecializeinfer function copy_arrangement_body!(;
    @nospecialize(destination::VectorDataSinks),
    source::HeatmapSide,
)::Nothing
    put_arrangement_data!(destination, side_data(source).arrangement)
    return nothing
end

# Each annotation is a new struct, which shares the arrays of the source's.
function copy_annotations_body!(; destination::HeatmapSide, source::HeatmapSide)::Nothing
    destination_data = side_data(destination)
    source_data = side_data(source)
    destination_data.annotations =
        AnnotationData[clone_part_sharing_data(annotation) for annotation in source_data.annotations]
    destination_data.annotations_order = source_data.annotations_order
    return nothing
end

# The configuration is a clone of the source's.
function copy_configuration_body!(; destination::HeatmapSide, source::HeatmapSide)::Nothing
    configuration = clone_part_sharing_data(side_configuration(source))
    if destination.is_rows
        destination.graph.configuration.rows = configuration
    else
        destination.graph.configuration.columns = configuration
    end
    reset_side_placement!(destination)
    return nothing
end

function copy_side_body!(; destination::HeatmapSide, source::HeatmapSide, placement::SidePlacement)::Nothing
    copy_entities!(; destination, source)
    copy_arrangement!(; destination, source)
    copy_annotations!(; destination, source)
    copy_configuration!(; destination, source)
    put_placement!(destination, placement)
    return nothing
end

# The sides of a heatmap among the `sinks`, whose placement is recomputed from their data on next use.
Base.@nospecializeinfer function reset_sides_placement!(
    @nospecialize(sinks::Union{AnyContainer, ConfigurationLeaf, Tuple, AbstractVector}),
)::Nothing
    for sink in (sinks isa Union{Tuple, AbstractVector} ? sinks : (sinks,))
        if sink isa HeatmapSide
            reset_side_placement!(sink)
        end
    end
    return nothing
end

# Forget the cached placement of the graph of a heatmap `side`.
function reset_side_placement!(side::HeatmapSide)::Nothing
    reset_placement!(side.graph)
    return nothing
end

# The `sinks` as a collection: a single sink (or a whole graph) on its own. A collection is asserted rather than typed,
# because a literal vector of several kinds of sink is a `Vector{Any}`.
function sinks_collection(sinks::Union{Tuple, AbstractVector})::Union{Tuple, AbstractVector}
    assert_sinks(sinks)
    return sinks
end

Base.@nospecializeinfer function sinks_collection(@nospecialize(sink::Union{AnySink, Graph}))::Tuple
    return (sink,)
end

function assert_sinks(sinks::Union{Tuple, AbstractVector})::Nothing
    for sink in sinks
        @assert sink isa AnySink "not a graph data or configuration struct: $(typeof(sink))"
    end
    return nothing
end

end  # module
