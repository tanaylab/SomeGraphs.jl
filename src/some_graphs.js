// Complete a scripted SomeGraphs figure once a browser draws it. `some_graphs_attach(graph, plotly)` applies this to a
// Plotly `graph` element. A page may hold several copies of Plotly, and a graph must be changed by the copy which drew
// it, so this takes that copy as `plotly` (by default the global `Plotly`). It does four things, each only to a graph
// which needs it.
//
// It keeps the sizes which SomeGraphs gives in pixels (e.g. the gaps between the groups of a heatmap) exact, whatever
// the size the graph is drawn at. SomeGraphs lays out the graph for one size, and records in the layout's `meta` how
// each field which depends on the plot's size follows it (see `PixelPatches`). This applies them after every render.
//
// It keeps the plot area of a graph with the same scale and explicit ranges on both axes at the size the scale allows,
// at the left (and the top), with the side panel (legends, their title labels and color bars) right after it, so the
// excess width is past the side panel. SomeGraphs does the same when it knows the figure's size
// (`fit_same_scale_domains!`). This does it in the browser, after every render, since the width may change. It is
// attached once; each render checks the graph anew, so the element may be redrawn with another figure.
//
// It keeps each positioned axis line of a graph with the same scale at its value of the other axis, and the titles of
// the axes at the edges of the plot area. Plotly may widen a range, or shrink a domain, to keep the scale, which moves
// that value; SomeGraphs records the values in the layout's `meta` (see `axis_line_place`).
//
// It builds the hover text of each cell of a heatmap, which a scripted figure doesn't hold, from what the trace's
// `meta` holds (see `heatmap_scripted_hovers`). The text is the same as a full figure's.

// How close two positions (fractions of the plot area) must be to count as the same.
const SOME_GRAPHS_SAME_SCALE_TOLERANCE = 1e-4;

// The events after which the graph is checked again. A resize may come as a relayout without a full redraw.
const SOME_GRAPHS_RENDER_EVENTS = ["plotly_afterplot", "plotly_relayout", "plotly_update"];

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
  for (const event of SOME_GRAPHS_RENDER_EVENTS) {
    graph.on(event, () => some_graphs_fit_same_scale_layout(graph, plotly));
  }
  some_graphs_fit_same_scale_layout(graph, plotly);
}

// The key of the layout's `meta` holding where each positioned axis line is, in the values of the other axis.
const SOME_GRAPHS_AXIS_LINES_KEY = "some_graphs_axis_lines";

// Place each positioned axis line of the `graph` at its value of the other axis, and the titles of the axes at the
// edges of the plot area, as Plotly draws the axes now.
function some_graphs_place_axis_lines(graph, plotly) {
  const lines = graph.layout?.meta?.[SOME_GRAPHS_AXIS_LINES_KEY];
  const full = graph._fullLayout;
  if (!lines || !full || !full.xaxis || !full.yaxis) {
    return;
  }
  const update = {};
  const change = (path, current, value) => {
    if (current === undefined || Math.abs(current - value) > SOME_GRAPHS_SAME_SCALE_TOLERANCE) {
      update[path] = value;
    }
  };
  for (const [axis, value] of Object.entries(lines)) {
    const other = full[axis === "xaxis" ? "yaxis" : "xaxis"];
    const [low, high] = other.range;
    const [start, end] = other.domain;
    change(`${axis}.position`, graph.layout[axis].position, start + ((value - low) / (high - low)) * (end - start));
  }
  const [x_start, x_end] = full.xaxis.domain;
  const [y_start, y_end] = full.yaxis.domain;
  (graph.layout.annotations || []).forEach((annotation, index) => {
    if (annotation.name === "xaxis title") {
      change(`annotations[${index}].x`, annotation.x, (x_start + x_end) / 2);
      change(`annotations[${index}].y`, annotation.y, y_start);
    } else if (annotation.name === "yaxis title") {
      change(`annotations[${index}].x`, annotation.x, x_start);
      change(`annotations[${index}].y`, annotation.y, (y_start + y_end) / 2);
    }
  });
  if (Object.keys(update).length > 0) {
    plotly.relayout(graph, update);
  }
}

function some_graphs_keep_axis_lines(graph, plotly = window.Plotly) {
  if (graph._some_graphs_is_axis_lines_attached) {
    return;
  }
  graph._some_graphs_is_axis_lines_attached = true;
  for (const event of SOME_GRAPHS_RENDER_EVENTS) {
    graph.on(event, () => some_graphs_place_axis_lines(graph, plotly));
  }
  some_graphs_place_axis_lines(graph, plotly);
}

// The key of the layout's `meta` holding what keeps the graph's pixel sizes exact (see `PixelPatches`).
const SOME_GRAPHS_PIXELS_KEY = "some_graphs_pixels";

// How close a patched value must be to the value it replaces to count as the same, relative to its size.
const SOME_GRAPHS_PIXELS_TOLERANCE = 1e-6;

// The value of a `scalar` of the pixel patches (see `add_pixel_scalar!`), for the plot's `size` as drawn (Plotly's
// `_fullLayout._size`).
function some_graphs_pixel_scalar(scalar, size) {
  const length = scalar.axis === "x" ? size.w : size.h;
  if (scalar.entries === undefined) {
    return 1 / length;
  }
  return scalar.entries / (scalar.part[0] * length + scalar.part[1] - scalar.gap_pixels);
}

// Apply the pixel patches of the `graph` (see `add_pixel_patch!`) for the size it is drawn at, in one update, unless
// none of them changes anything.
function some_graphs_apply_pixels(graph, plotly) {
  const pixels = graph.layout && graph.layout.meta && graph.layout.meta[SOME_GRAPHS_PIXELS_KEY];
  if (!pixels || !graph._fullLayout || !graph._fullLayout._size) {
    return;
  }
  const scalars = {};
  for (const [name, scalar] of Object.entries(pixels.scalars)) {
    scalars[name] = some_graphs_pixel_scalar(scalar, graph._fullLayout._size);
  }
  const patched = (base, rate, scalar) =>
    Array.isArray(base)
      ? base.map((each, index) => (each === null ? null : each + rate[index] * scalar))
      : base + rate * scalar;
  const is_close = (current, value) =>
    current === null || current === undefined || value === null
      ? current === value
      : Math.abs(current - value) <= SOME_GRAPHS_PIXELS_TOLERANCE * Math.max(1, Math.abs(value));
  const is_same = (current, value) =>
    Array.isArray(value)
      ? Boolean(current) &&
        current.length === value.length &&
        value.every((each, index) => is_close(current[index], each))
      : is_close(current, value);
  // The value at a `path` of the layout, as Plotly's `update` takes it (e.g. `xaxis2.range` or `shapes[3].x0`).
  const layout_value = (path) =>
    path
      .split(/[.[\]]/)
      .filter((part) => part !== "")
      .reduce((value, part) => (value === undefined || value === null ? undefined : value[part]), graph.layout);

  const values_per_trace = new Map();
  const layout_update = { _doNotReportToPy: true };
  let is_changed = false;
  for (const patch of pixels.patches) {
    const value = patched(patch.base, patch.rate, scalars[patch.scalar]);
    if (patch.trace === undefined) {
      is_changed = is_changed || !is_same(layout_value(patch.path), value);
      layout_update[patch.path] = value;
    } else {
      is_changed = is_changed || !is_same(graph.data[patch.trace][patch.path], value);
      if (!values_per_trace.has(patch.trace)) {
        values_per_trace.set(patch.trace, {});
      }
      values_per_trace.get(patch.trace)[patch.path] = value;
    }
  }
  if (!is_changed) {
    return;
  }

  // Plotly's `update` gives each trace the value at its place in each field's array, so a trace without a patch of
  // a field gets its current value. Plotly's notebook widget doesn't send the change back to Python (as for hovers).
  const traces = [...values_per_trace.keys()];
  const data_update = { _doNotReportToPy: true };
  for (const path of new Set(traces.flatMap((trace) => Object.keys(values_per_trace.get(trace))))) {
    data_update[path] = traces.map((trace) => values_per_trace.get(trace)[path] ?? graph.data[trace][path]);
  }
  plotly.update(graph, data_update, layout_update, traces);
}

function some_graphs_keep_pixels(graph, plotly = window.Plotly) {
  if (graph._some_graphs_is_keeping_pixels) {
    return;
  }
  graph._some_graphs_is_keeping_pixels = true;
  for (const event of SOME_GRAPHS_RENDER_EVENTS) {
    graph.on(event, () => some_graphs_apply_pixels(graph, plotly));
  }
  some_graphs_apply_pixels(graph, plotly);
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
  // A figure leaves out an empty list, such as the lines of cells which have no hover lines of their own.
  const lines = (hovers.cells || []).map((line) => {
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
  some_graphs_keep_pixels(graph, plotly);
  some_graphs_fit_same_scale(graph, plotly);
  some_graphs_keep_axis_lines(graph, plotly);
  some_graphs_build_hovers(graph, plotly);
}
