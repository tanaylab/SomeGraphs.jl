// Keep the plot area of a graph with the same scale and explicit ranges on both axes at the size the scale allows, at
// the left (and the top), with the side panel (legends, their title labels and color bars) right after it, so the
// excess width is past the side panel. SomeGraphs does the same when it knows the figure's size
// (`fit_same_scale_domains!`). This does it in the page, after every render, since the page's width may change.
(function () {
  // How close two positions (fractions of the plot area) must be to count as the same.
  const TOLERANCE = 1e-4;

  // The side panel's items which are anchored at the plot area's right edge: legends, color bars, and (title) labels.
  function rightEdgeItems(graph, edge) {
    const layout = graph.layout;
    const items = [];
    for (const key of Object.keys(layout)) {
      const value = layout[key];
      if (key.startsWith("legend") && value && Math.abs((value.x ?? 1) - edge) < TOLERANCE) {
        items.push(`${key}.x`);
      } else if (key.startsWith("coloraxis") && value && value.colorbar &&
                 Math.abs((value.colorbar.x ?? 1) - edge) < TOLERANCE) {
        items.push(`${key}.colorbar.x`);
      }
    }
    (layout.annotations || []).forEach((annotation, index) => {
      if (annotation.xref === "paper" && Math.abs((annotation.x ?? 0) - edge) < TOLERANCE) {
        items.push(`annotations[${index}].x`);
      }
    });
    return items;
  }

  function fit(graph, items) {
    const full = graph._fullLayout;
    const xRange = graph.layout.xaxis.range;
    const yRange = graph.layout.yaxis.range;
    const xSpan = Math.abs(xRange[1] - xRange[0]);
    const ySpan = Math.abs(yRange[1] - yRange[0]);
    const pixelsPerUnit = Math.min(full._size.w / xSpan, full._size.h / ySpan);
    const xFraction = (xSpan * pixelsPerUnit) / full._size.w;
    const yFraction = (ySpan * pixelsPerUnit) / full._size.h;
    const xDomain = graph.layout.xaxis.domain || [0, 1];
    const yDomain = graph.layout.yaxis.domain || [0, 1];
    if (Math.abs(xDomain[1] - xFraction) < TOLERANCE && Math.abs(yDomain[0] - (1 - yFraction)) < TOLERANCE) {
      return;
    }
    const update = { "xaxis.domain": [0, xFraction], "yaxis.domain": [1 - yFraction, 1] };
    for (const item of items) {
      update[item] = xFraction;
    }
    Plotly.relayout(graph, update);
  }

  function attach(graph) {
    const layout = graph.layout;
    if (!layout || !layout.xaxis || !layout.yaxis || !layout.xaxis.range || !layout.yaxis.range ||
        layout.yaxis.scaleanchor !== "x") {
      return;
    }
    const items = rightEdgeItems(graph, (layout.xaxis.domain || [0, 1])[1]);
    graph.on("plotly_afterplot", () => fit(graph, items));
    fit(graph, items);
  }

  window.addEventListener("load", () => {
    for (const graph of document.querySelectorAll(".js-plotly-plot")) {
      attach(graph);
    }
  });
})();
