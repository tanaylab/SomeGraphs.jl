# Test the result of each family of gestures on the page of a `graph` in a browser (see `browser_failures`). A page has
# a legend click only if it `has_legend`, and a box selection only if it `has_selection`.
function test_browser_gestures(graph::Graph; has_legend::Bool, has_selection::Bool)::Nothing
    page_path = tempname() * ".html"
    save_graph(graph, page_path)
    results = browser_gestures([page_path])
    expected_gestures = ["box_zoom", "wheel", "pan", "double_click", "reset_axes", "autoscale", "resize"]
    if has_legend
        push!(expected_gestures, "legend_click")
    end
    if has_selection
        push!(expected_gestures, "box_select")
    end
    @test sort!([result["gesture"] for result in results]) == sort!(expected_gestures)
    @test browser_failures(results) == []
    return nothing
end

nested_test("browser") do
    nested_test("points") do
        test_browser_gestures(interactions_points_graph(); has_legend = true, has_selection = true)
        return nothing
    end

    nested_test("heatmap") do
        test_browser_gestures(interactions_heatmap_graph(); has_legend = false, has_selection = true)
        return nothing
    end

    # Plotly gives these distributions no selection button.
    nested_test("distributions") do
        test_browser_gestures(interactions_distributions_graph(); has_legend = false, has_selection = false)
        return nothing
    end
end
