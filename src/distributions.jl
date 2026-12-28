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

using ..Common
using ..Validations

import ..Validations.Maybe

# The hand-written `DistributionStyle`, which the converter reads. See the generated one.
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

# The hand-written `DistributionConfiguration`, which the converter reads. See the generated one.
@kwdef mutable struct DistributionConfiguration <: Validated
    values_orientation::ValuesOrientation = HorizontalValues
    style::DistributionStyle = CurveDistribution
    line::LineConfiguration = LineConfiguration(; is_filled = true)
    normalize::Bool = false
    cumulative_descending::Bool = false
    points_title::Maybe{String} = nothing
end

# The hand-written `DistributionGraphConfiguration`, which the converter reads. See the generated one.
@kwdef mutable struct DistributionGraphConfiguration <: AbstractGraphConfiguration
    figure::FigureConfiguration = FigureConfiguration()
    distribution::DistributionConfiguration = DistributionConfiguration()
    value_axis::AxisConfiguration = AxisConfiguration()
    value_bands::BandsConfiguration = BandsConfiguration()
    density_axis::AxisConfiguration = AxisConfiguration()
    cumulative_bands::BandsConfiguration = BandsConfiguration()
end

# The hand-written `DistributionsGraphConfiguration`, which the converter reads. See the generated one.
@kwdef mutable struct DistributionsGraphConfiguration <: AbstractGraphConfiguration
    figure::FigureConfiguration = FigureConfiguration()
    distribution::DistributionConfiguration = DistributionConfiguration()
    value_axis::AxisConfiguration = AxisConfiguration()
    value_bands::BandsConfiguration = BandsConfiguration()
    density_axis::AxisConfiguration = AxisConfiguration()
    series_axis::AxisConfiguration = AxisConfiguration()
    sub_graphs::SubGraphsConfiguration = SubGraphsConfiguration(; separate = true)
end

# The hand-written `DistributionData`, which the converter reads. See the generated one.
@kwdef mutable struct DistributionData <: AbstractPartData
    values::VectorTitledData = VectorTitledData()
    points::VectorEntitiesData = VectorEntitiesData()
    name::Maybe{String} = nothing
    hover::Maybe{String} = nothing
    is_shown::Bool = true
    color::Maybe{String} = nothing
end

# The hand-written `DistributionGraphData`, which the converter reads. See the generated one.
@kwdef mutable struct DistributionGraphData <: AbstractGraphData
    figure_title::Maybe{String} = nothing
    distribution::DistributionData = DistributionData()
    value_bands::BandsData = BandsData()
    cumulative_bands::BandsData = BandsData()
end

# The hand-written `DistributionsGraphData`, which the converter reads. See the generated one.
@kwdef mutable struct DistributionsGraphData <: AbstractGraphData
    figure_title::Maybe{String} = nothing
    distributions::Vector{DistributionData} = DistributionData[]
    order::Maybe{Vector{Int32}} = nothing
    density_axis_title::Maybe{String} = nothing
    series_axis_title::Maybe{String} = nothing
    value_bands::BandsData = BandsData()
end

# The hand-written `DistributionGraph`, which the converter reads. See the generated one.
const DistributionGraph = Graph{DistributionGraphData, DistributionGraphConfiguration}

# The hand-written `DistributionsGraph`, which the converter reads. See the generated one.
const DistributionsGraph = Graph{DistributionsGraphData, DistributionsGraphConfiguration}

end  # module
