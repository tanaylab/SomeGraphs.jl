"""
Wrappers around Plotly to generate some kinds of graphs.

The included modules are:

![](assets/modules.svg)
"""
module SomeGraphs

using Reexport

include("validations.jl")

include(joinpath("..", "vendored", "SomeGraphsSchema.jl"))
@reexport using .SomeGraphsSchema: DrawingFormat, HtmlFormat, PdfFormat, PngFormat, StandaloneHtmlFormat, SvgFormat

include("number_texts.jl")
@reexport using .NumberTexts

include("templates.jl")
@reexport using .Templates

include("common.jl")
@reexport using .Common

include("utilities.jl")

include("export_driver.jl")

include("distributions.jl")
@reexport using .Distributions

include("scatters.jl")
@reexport using .Scatters

include("bars.jl")
@reexport using .Bars

include("heatmaps.jl")
@reexport using .Heatmaps

include("sources.jl")
@reexport using .Sources

include("schema_converter.jl")

include("images.jl")

include("pages.jl")

include("workloads.jl")

end  # module
