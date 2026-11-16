// Complete a scripted SomeGraphs figure once a browser draws it. `someGraphsAttach(graph, plotly)` applies this to a
// Plotly `graph` element. A page may hold several copies of Plotly, and a graph must be changed by the copy which drew
// it, so this takes that copy as `plotly` (by default the global `Plotly`). It does two things, each only to a graph
// which needs it.
//
// It keeps the plot area of a graph with the same scale and explicit ranges on both axes at the size the scale allows,
// at the left (and the top), with the side panel (legends, their title labels and color bars) right after it, so the
// excess width is past the side panel. SomeGraphs does the same when it knows the figure's size
// (`fit_same_scale_domains!`). This does it in the browser, after every render, since the width may change. It is
// attached once; each render checks the graph anew, so the element may be redrawn with another figure.
//
// It builds the hover text of each cell of a heatmap, which a scripted figure doesn't hold, from what the trace's `meta`
// holds (see `heatmap_scripted_hovers`). The text is the same as a full figure's.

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

// The key of a trace's `meta` holding what the hovers of its cells are built from.
const SOME_GRAPHS_HOVERS_KEY = "some_graphs_hovers";

// The value a cell's `z` was scaled from, by the colors `scale` of the heatmap (the inverse of `scale_axis_value`).
function someGraphsUnscaledValue(z, scale) {
  const factor = scale.percent ? 100 : 1;
  // An absent value is left out of the figure's JSON, so it is `undefined` here.
  if (scale.log_base == null) {
    return (z - scale.regularization) / factor;
  }
  return Math.pow(scale.log_base, z) / factor - scale.regularization;
}

// The text of a cell's hover `line` (an entry of `hovers.cells`), at the `row` and the `column` of the trace. The
// matrices of the trace are given by column (it is transposed).
function someGraphsCellLineText(line, hovers, z, row, column) {
  if (line.texts !== undefined) {
    return line.texts[column][row];
  }
  const value = line.z ? someGraphsUnscaledValue(z[column][row], hovers.z_scale) : line.values[column][row];
  const text = line.format(value);
  return line.title == null ? text : `${line.title}: ${text}`;
}

// The hover text of each cell of a heatmap `trace`, by row and column, as a full figure holds it: the cell's lines
// (each but a line it already has), then its row's hover, then its column's. A gap cell has an empty hover.
function someGraphsCellsTexts(trace, hovers) {
  const z = trace.z;
  const lines = hovers.cells.map((line) =>
    line.format === undefined ? line : { ...line, format: new Function(`return ${line.format};`)() });
  const texts = [];
  for (let row = 0; row < z[0].length; row++) {
    const rowTexts = [];
    for (let column = 0; column < z.length; column++) {
      if (z[column][row] === null) {
        rowTexts.push("");
        continue;
      }
      let cellText = null;
      for (const line of lines) {
        const text = someGraphsCellLineText(line, hovers, z, row, column);
        if (cellText === null) {
          cellText = text;
        } else if (!cellText.split("<br>").includes(text)) {
          cellText = `${cellText}<br>${text}`;
        }
      }
      const parts = [cellText, hovers.rows && hovers.rows[row], hovers.columns && hovers.columns[column]];
      rowTexts.push(parts.filter((part) => part !== null && part !== undefined && part !== "").join("<br>"));
    }
    texts.push(rowTexts);
  }
  return texts;
}

// Build the hovers of the cells of each heatmap trace of the `graph` which holds what they are built from, unless they
// were built already.
function someGraphsBuildHovers(graph, plotly) {
  (graph.data || []).forEach((trace, index) => {
    const hovers = trace.meta && trace.meta[SOME_GRAPHS_HOVERS_KEY];
    if (hovers && trace.text === undefined) {
      const texts = someGraphsCellsTexts(trace, hovers);
      // Plotly's notebook widget sends a change made in the browser back to Python, unless it is marked this way. The
      // texts are made from what Python already has, so sending them back would only cost their transfer.
      const update = { text: [texts], hovertemplate: "%{text}<extra></extra>", hoverinfo: null, _doNotReportToPy: true };
      plotly.restyle(graph, update, [index]);
    }
  });
}

function someGraphsAttach(graph, plotly = window.Plotly) {
  someGraphsFitSameScale(graph, plotly);
  someGraphsBuildHovers(graph, plotly);
}
