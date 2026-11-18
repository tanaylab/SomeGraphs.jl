// Complete a scripted SomeGraphs figure once a browser draws it. `some_graphs_attach(graph, plotly)` applies this to a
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
// It builds the hover text of each cell of a heatmap, which a scripted figure doesn't hold, from what the trace's
// `meta` holds (see `heatmap_scripted_hovers`). The text is the same as a full figure's.

// How close two positions (fractions of the plot area) must be to count as the same.
const SOME_GRAPHS_SAME_SCALE_TOLERANCE = 1e-4;

// The events after which the graph is checked again. A resize may come as a relayout without a full redraw.
const SOME_GRAPHS_SAME_SCALE_EVENTS = ["plotly_afterplot", "plotly_relayout", "plotly_update"];

// The side panel's items of a `graph` which are anchored at the plot area's right `edge`: legends, color bars, and
// (title) labels, as the keys `Plotly.relayout` takes.
function some_graphs_right_edge_items(graph, edge) {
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
function some_graphs_fit_same_scale_domains(graph, items, plotly) {
  const full = graph._fullLayout;
  const x_range = graph.layout.xaxis.range;
  const y_range = graph.layout.yaxis.range;
  const x_span = Math.abs(x_range[1] - x_range[0]);
  const y_span = Math.abs(y_range[1] - y_range[0]);
  const pixels_per_unit = Math.min(full._size.w / x_span, full._size.h / y_span);
  const x_fraction = (x_span * pixels_per_unit) / full._size.w;
  const y_fraction = (y_span * pixels_per_unit) / full._size.h;
  const x_domain = graph.layout.xaxis.domain || [0, 1];
  const y_domain = graph.layout.yaxis.domain || [0, 1];
  if (Math.abs(x_domain[1] - x_fraction) < SOME_GRAPHS_SAME_SCALE_TOLERANCE &&
      Math.abs(y_domain[0] - (1 - y_fraction)) < SOME_GRAPHS_SAME_SCALE_TOLERANCE) {
    return;
  }
  const update = { "xaxis.domain": [0, x_fraction], "yaxis.domain": [1 - y_fraction, 1] };
  for (const item of items) {
    update[item] = x_fraction;
  }
  plotly.relayout(graph, update);
}

// Fit the `graph` as it is drawn now, if it keeps the same scale with explicit ranges on both axes.
function some_graphs_fit_same_scale_layout(graph, plotly) {
  const layout = graph.layout;
  if (!layout || !layout.xaxis || !layout.yaxis || !layout.xaxis.range || !layout.yaxis.range ||
      layout.yaxis.scaleanchor !== "x" || !graph._fullLayout || !graph._fullLayout._size) {
    return;
  }
  const items = some_graphs_right_edge_items(graph, (layout.xaxis.domain || [0, 1])[1]);
  some_graphs_fit_same_scale_domains(graph, items, plotly);
}

function some_graphs_fit_same_scale(graph, plotly = window.Plotly) {
  if (graph._some_graphs_is_same_scale_attached) {
    return;
  }
  graph._some_graphs_is_same_scale_attached = true;
  for (const event of SOME_GRAPHS_SAME_SCALE_EVENTS) {
    graph.on(event, () => some_graphs_fit_same_scale_layout(graph, plotly));
  }
  some_graphs_fit_same_scale_layout(graph, plotly);
}

// The key of a trace's `meta` holding what the hovers of its cells are built from.
const SOME_GRAPHS_HOVERS_KEY = "some_graphs_hovers";

// The value a cell's `z` was scaled from, by the colors `scale` of the heatmap (the inverse of `scale_axis_value`).
function some_graphs_unscaled_value(z, scale) {
  const factor = scale.percent ? 100 : 1;
  // An absent value is left out of the figure's JSON, so it is `undefined` here.
  if (scale.log_base == null) {
    return (z - scale.regularization) / factor;
  }
  return Math.pow(scale.log_base, z) / factor - scale.regularization;
}

// The typed array of each type of the elements of a binary Plotly array (see `binary_matrix`).
const SOME_GRAPHS_DTYPES = {
  f4: Float32Array,
  f8: Float64Array,
  i1: Int8Array,
  u1: Uint8Array,
  i2: Int16Array,
  u2: Uint16Array,
  i4: Int32Array,
  u4: Uint32Array,
};

// The elements of a binary Plotly `matrix` (column by column), and its number of rows. This decodes it itself, since
// Plotly keeps only its own private copy of the decoded `z`.
function some_graphs_matrix(matrix) {
  const bytes = Uint8Array.from(atob(matrix.bdata), (character) => character.charCodeAt(0));
  const n_rows = Number(matrix.shape.split(",")[1]);
  return { elements: new SOME_GRAPHS_DTYPES[matrix.dtype](bytes.buffer), n_rows };
}

// The text of a cell's hover `line` (an entry of `hovers.cells`), at the `row` and the `column` of the trace, whose `z`
// is given. The matrices of the trace are given by column (it is transposed).
function some_graphs_cell_line_text(line, hovers, z, row, column) {
  if (line.texts !== undefined) {
    return line.texts[column][row];
  }
  const index = column * z.n_rows + row;
  const value = line.z ? some_graphs_unscaled_value(z.elements[index], hovers.z_scale) : line.values.elements[index];
  const text = line.format(value);
  return line.title == null ? text : `${line.title}: ${text}`;
}

// The hover text of each cell of a heatmap `trace`, by row and column, as a full figure holds it: the cell's lines
// (each but a line it already has), then its row's hover, then its column's. A gap cell has an empty hover.
function some_graphs_cells_texts(trace, hovers) {
  const z = some_graphs_matrix(trace.z);
  const n_columns = z.elements.length / z.n_rows;
  const lines = hovers.cells.map((line) => {
    if (line.format === undefined) {
      return line;
    }
    const format = new Function(`return ${line.format};`)();
    return line.z ? { ...line, format } : { ...line, format, values: some_graphs_matrix(line.values) };
  });
  const texts = [];
  for (let row = 0; row < z.n_rows; row++) {
    const row_texts = [];
    for (let column = 0; column < n_columns; column++) {
      if (Number.isNaN(z.elements[column * z.n_rows + row])) {
        row_texts.push("");
        continue;
      }
      let cell_text = null;
      for (const line of lines) {
        const text = some_graphs_cell_line_text(line, hovers, z, row, column);
        if (cell_text === null) {
          cell_text = text;
        } else if (!cell_text.split("<br>").includes(text)) {
          cell_text = `${cell_text}<br>${text}`;
        }
      }
      const parts = [cell_text, hovers.rows && hovers.rows[row], hovers.columns && hovers.columns[column]];
      row_texts.push(parts.filter((part) => part !== null && part !== undefined && part !== "").join("<br>"));
    }
    texts.push(row_texts);
  }
  return texts;
}

// Build the hovers of the cells of each heatmap trace of the `graph` which holds what they are built from, unless they
// were built already.
function some_graphs_build_hovers(graph, plotly) {
  (graph.data || []).forEach((trace, index) => {
    const hovers = trace.meta && trace.meta[SOME_GRAPHS_HOVERS_KEY];
    if (hovers && trace.text === undefined) {
      const texts = some_graphs_cells_texts(trace, hovers);
      // Plotly's notebook widget sends a change made in the browser back to Python, unless it is marked this way. The
      // texts are made from what Python already has, so sending them back would only cost their transfer.
      const update = {
        text: [texts],
        hovertemplate: "%{text}<extra></extra>",
        hoverinfo: null,
        _doNotReportToPy: true,
      };
      plotly.restyle(graph, update, [index]);
    }
  });
}

function some_graphs_attach(graph, plotly = window.Plotly) {
  some_graphs_fit_same_scale(graph, plotly);
  some_graphs_build_hovers(graph, plotly);
}
