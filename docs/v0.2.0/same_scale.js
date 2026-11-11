// Keep the plot area of a graph with the same scale and explicit ranges on both axes at the size the scale allows, at
// the left (and the top), with the side panel (legends, their title labels and color bars) right after it, so the
// excess width is past the side panel. SomeGraphs does the same when it knows the figure's size
// (`fit_same_scale_domains!`). This does it in the browser, after every render, since the width may change.
//
// `someGraphsFitSameScale(graph, plotly)` attaches this to a Plotly `graph` element, once. Each render checks the graph
// anew, so the element may be redrawn with another figure. A graph without the same scale and explicit ranges is left
// alone. A page may hold several copies of Plotly, and a graph must be changed by the copy which drew it, so this takes
// that copy as `plotly` (by default the global `Plotly`).

// How close two positions (fractions of the plot area) must be to count as the same.
const SOME_GRAPHS_SAME_SCALE_TOLERANCE = 1e-4;

// The events after which the graph is checked again. A resize may come as a relayout without a full redraw.
const SOME_GRAPHS_SAME_SCALE_EVENTS = ["plotly_afterplot", "plotly_relayout", "plotly_update"];

// The side panel's items of a `graph` which are anchored at the plot area's right `edge`: legends, color bars, and
// (title) labels, as the keys `Plotly.relayout` takes.
function someGraphsRightEdgeItems(graph, edge) {
  const layout = graph.layout;
  const items = [];
  for (const key of Object.keys(layout)) {
    const value = layout[key];
    if (key.startsWith("legend") && value && Math.abs((value.x ?? 1) - edge) < SOME_GRAPHS_SAME_SCALE_TOLERANCE) {
      items.push(`${key}.x`);
    } else if (key.startsWith("coloraxis") && value && value.colorbar &&
               Math.abs((value.colorbar.x ?? 1) - edge) < SOME_GRAPHS_SAME_SCALE_TOLERANCE) {
      items.push(`${key}.colorbar.x`);
    }
  }
  (layout.annotations || []).forEach((annotation, index) => {
    if (annotation.xref === "paper" && Math.abs((annotation.x ?? 0) - edge) < SOME_GRAPHS_SAME_SCALE_TOLERANCE) {
      items.push(`annotations[${index}].x`);
    }
  });
  return items;
}

// Lay out the plot area of the `graph` at the size the scale allows, and move its side panel's `items` after it.
function someGraphsFitSameScaleDomains(graph, items, plotly) {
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
  if (Math.abs(xDomain[1] - xFraction) < SOME_GRAPHS_SAME_SCALE_TOLERANCE &&
      Math.abs(yDomain[0] - (1 - yFraction)) < SOME_GRAPHS_SAME_SCALE_TOLERANCE) {
    return;
  }
  const update = { "xaxis.domain": [0, xFraction], "yaxis.domain": [1 - yFraction, 1] };
  for (const item of items) {
    update[item] = xFraction;
  }
  plotly.relayout(graph, update);
}

// Fit the `graph` as it is drawn now, if it keeps the same scale with explicit ranges on both axes.
function someGraphsFitSameScaleLayout(graph, plotly) {
  const layout = graph.layout;
  if (!layout || !layout.xaxis || !layout.yaxis || !layout.xaxis.range || !layout.yaxis.range ||
      layout.yaxis.scaleanchor !== "x" || !graph._fullLayout || !graph._fullLayout._size) {
    return;
  }
  const items = someGraphsRightEdgeItems(graph, (layout.xaxis.domain || [0, 1])[1]);
  someGraphsFitSameScaleDomains(graph, items, plotly);
}

function someGraphsFitSameScale(graph, plotly = window.Plotly) {
  if (graph._someGraphsIsSameScaleAttached) {
    return;
  }
  graph._someGraphsIsSameScaleAttached = true;
  for (const event of SOME_GRAPHS_SAME_SCALE_EVENTS) {
    graph.on(event, () => someGraphsFitSameScaleLayout(graph, plotly));
  }
  someGraphsFitSameScaleLayout(graph, plotly);
}
