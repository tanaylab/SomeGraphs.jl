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

using ..Common
using ..Validations

import ..Validations.Maybe

# The hand-written `BarsConfiguration`, which the converter reads. See the generated one.
@kwdef mutable struct BarsConfiguration <: Validated
    gap::Int = 2
end

# The hand-written `BarsGraphConfiguration`, which the converter reads. See the generated one.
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

# The hand-written `BarsGraphData`, which the converter reads. See the generated one.
@kwdef mutable struct BarsGraphData <: AbstractGraphData
    figure_title::Maybe{String} = nothing
    values::VectorTitledData = VectorTitledData()
    bars::VectorEntitiesData = VectorEntitiesData()
    colors::VectorTitledData = VectorTitledData()
    annotations::Vector{AnnotationData} = AnnotationData[]
    annotations_order::Maybe{Vector{Int32}} = nothing
    value_bands::BandsData = BandsData()
end

# The hand-written `BarsGraph`, which the converter reads. See the generated one.
const BarsGraph = Graph{BarsGraphData, BarsGraphConfiguration}

# The hand-written `SeriesBarsGraphConfiguration`, which the converter reads. See the generated one.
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

# The hand-written `SeriesData`, which the converter reads. See the generated one.
@kwdef mutable struct SeriesData <: AbstractPartData
    values::VectorTitledData = VectorTitledData()
    bars::VectorEntitiesData = VectorEntitiesData()
    name::Maybe{String} = nothing
    hover::Maybe{String} = nothing
    is_shown::Bool = true
    color::Maybe{String} = nothing
end

# The hand-written `SeriesBarsGraphData`, which the converter reads. See the generated one.
@kwdef mutable struct SeriesBarsGraphData <: AbstractGraphData
    figure_title::Maybe{String} = nothing
    series::Vector{SeriesData} = SeriesData[]
    order::Maybe{Vector{Int32}} = nothing
    bars::VectorEntitiesData = VectorEntitiesData()
    annotations::Vector{AnnotationData} = AnnotationData[]
    annotations_order::Maybe{Vector{Int32}} = nothing
end

# The hand-written `SeriesBarsGraph`, which the converter reads. See the generated one.
const SeriesBarsGraph = Graph{SeriesBarsGraphData, SeriesBarsGraphConfiguration}

end
