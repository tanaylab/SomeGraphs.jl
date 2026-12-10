// Complete a scripted SomeGraphs figure once a browser draws it. `some_graphs_attach(graph, plotly)` applies this to a
// Plotly `graph` element. A page may hold several copies of Plotly, and a graph must be changed by the copy which drew
// it, so this takes that copy as `plotly` (by default the global `Plotly`). It does eight things, each only to a graph
// which needs it.
//
// It keeps the sizes which SomeGraphs gives in pixels (e.g. the gaps between the groups of a heatmap) exact, whatever
// the size the graph is drawn at. SomeGraphs lays out the graph for one size, and records in the layout's `meta` how
// each field which depends on the plot's size follows it (see `PixelPatches`). This applies them after every render,
// except to a range the user moved (by a zoom or a pan).
//
// It keeps the plot area of a graph with the same scale and explicit ranges on both axes at the size the scale allows,
// at the left (and the top), with the side panel (legends, their title labels and color bars) right after it, so the
// excess width is past the side panel. SomeGraphs does the same when it knows the figure's size
// (`fit_same_scale_domains!`). This does it in the browser, after every render, since the width may change. It is
// attached once; each render checks the graph anew, so the element may be redrawn with another figure.
//
// It keeps each positioned axis line at its value of the other axis, or at the nearest edge of the plot area while
// that value is out of the shown range, and the titles of the axes at the edges of the plot area. Plotly keeps an axis
// line at its place on the paper, while a zoom or a pan (or Plotly keeping the same scale) moves the ranges;
// SomeGraphs records the values in the layout's `meta` (see `axis_line_place`).
//
// It disables the drag strips which Plotly lays beside an axis line inside the plot area (e.g. at zero), after every
// render. Over the data they would turn a zoom, pan or selection which starts on them into a move of that one axis. It
// also disables the drag corners of a subplot which shares an axis with another. They would take the drags of a
// neighbor's strips.
//
// It keeps each twin axis (e.g. the log ticks over a hidden linear axis) at the range of the axis it overlays, after
// every render, and disables its drag strips. Plotly moves the twin with the other axis only by a drag in the plot
// area.
//
// It lets the pointer pass through the outlines of the selections the graph draws, after every render. Over the data
// they would take every zoom, pan, wheel or double click which happens inside a selection.
//
// It builds the hover text of each cell of a heatmap, which a scripted figure doesn't hold, from what the trace's
// `meta` holds (see `heatmap_scripted_hovers`). The text is the same as a full figure's.
//
// It places the labels of the points again after every render, for the plot area as Plotly draws it, from what the
// layout's `meta` holds (see `set_layout_point_labels_meta!`). The placement is the same as SomeGraphs'. Each label is
// shown only while its point's trace is shown.
//
// A host which draws a new figure in place of the shown one with another `uirevision` purges the graph and draws it
// anew (so Plotly's double click resets the axes to the new figure's ranges), then attaches this again. Plotly drops the
// listeners of a purged graph, so the hooks are attached again, from a fresh start.

// How close two positions (fractions of the plot area) must be to count as the same.
const SOME_GRAPHS_SAME_SCALE_TOLERANCE = 1e-4;

// The events after which the graph is checked again. A resize may come as a relayout without a full redraw.
const SOME_GRAPHS_RENDER_EVENTS = ["plotly_afterplot", "plotly_relayout", "plotly_update"];

// Whether to make the `change` (anything `JSON.stringify` takes) which a render `hook` (its name) found the `graph`
// needs, or `null` if it needs none: not if it is the same change as the hook's last, with no render since in which it
// needed none. Plotly may undo such a change (e.g. its scale constraint shrinks the domains the same scale fit sets,
// after a double click resets the axes), so making it again would only repeat after every render, forever.
function some_graphs_is_change_due(graph, hook, change) {
  graph._some_graphs_last_change_per_hook ??= {};
  const last_change_per_hook = graph._some_graphs_last_change_per_hook;
  if (change === null) {
    delete last_change_per_hook[hook];
    return false;
  }
  const change_text = JSON.stringify(change);
  if (last_change_per_hook[hook] === change_text) {
    return false;
  }
  last_change_per_hook[hook] = change_text;
  return true;
}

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
    some_graphs_is_change_due(graph, "same_scale", null);
    return;
  }
  // Plotly's notebook widget doesn't send the change back to Python (as for hovers).
  const update = { _doNotReportToPy: true, "xaxis.domain": [0, x_fraction], "yaxis.domain": [1 - y_fraction, 1] };
  for (const item of items) {
    update[item] = x_fraction;
  }
  if (some_graphs_is_change_due(graph, "same_scale", update)) {
    plotly.relayout(graph, update);
  }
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
    // A value out of the shown range puts its axis line at the nearest edge of the plot area.
    const fraction = Math.min(1, Math.max(0, (value - low) / (high - low)));
    change(`${axis}.position`, graph.layout[axis].position, start + fraction * (end - start));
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
  // Plotly's notebook widget doesn't send the change back to Python (as for hovers).
  const marked_update = Object.keys(update).length > 0 ? { ...update, _doNotReportToPy: true } : null;
  if (some_graphs_is_change_due(graph, "axis_lines", marked_update)) {
    plotly.relayout(graph, marked_update);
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

// Plotly's drag strips of an axis: the middle and the two ends of a y axis, then of an x axis.
const SOME_GRAPHS_AXIS_STRIPS = ".nsdrag, .ndrag, .sdrag, .ewdrag, .wdrag, .edrag";

// Plotly's drag corners of a subplot, each of which moves one end of both its axes.
const SOME_GRAPHS_SUBPLOT_CORNERS = ".nwdrag, .nedrag, .swdrag, .sedrag";

// Disable the drag strips of the axes of the `graph` which lie over the plot area of their own subplot. Plotly lays an
// axis' strips beside its line, so the strips of an axis line inside the plot area (e.g. at zero) lie over the data.
// There, a zoom, pan or selection which starts on them would move that one axis instead. Plotly has no option for this,
// so these strips (Plotly's own elements) take no pointer events. A thin drag in the plot area still zooms one axis.
//
// Also disable the corners of each subplot which shares an axis with another (e.g. a dendogram and its heatmap). Such a
// corner only moves an end of each of its axes, which their own strips do as well. Plotly lays it past the plot area,
// where it may lie over the strips of the neighbor subplot, take their drags and move the wrong axis.
//
// Also disable the strips of a twin axis (see `some_graphs_is_twin_axis`). They lie over the strips of the axis it
// overlays, and would move the twin alone. A drag then moves the axis it overlays, which the twin follows.
function some_graphs_disable_inner_axis_strips(graph) {
  if (!graph.querySelectorAll) {
    return;
  }
  const plots = graph._fullLayout?._plots ?? {};
  // Plotly's subplots of an axis which overlays another (`mainplot` names the subplot they overlay) are not neighbors.
  const main_plots = Object.values(plots).filter((plot) => !plot.mainplot);
  for (const subplot of graph.querySelectorAll(".draglayer > g")) {
    const plot = plots[subplot.getAttribute("class")];
    if (plot?.mainplot && (some_graphs_is_twin_axis(plot.xaxis) || some_graphs_is_twin_axis(plot.yaxis))) {
      for (const handle of subplot.querySelectorAll(".drag")) {
        if (handle.onmousedown !== null) {
          handle.style.pointerEvents = "none";
        }
      }
      continue;
    }
    const plot_area = subplot.querySelector(".nsewdrag");
    if (!plot_area) {
      continue;
    }
    const area = plot_area.getBoundingClientRect();
    for (const strip of subplot.querySelectorAll(SOME_GRAPHS_AXIS_STRIPS)) {
      // Plotly itself disables the strips of fixed axes (no `onmousedown`, no pointer events), and they stay so.
      if (strip.onmousedown === null) {
        continue;
      }
      const box = strip.getBoundingClientRect();
      const is_inner =
        box.left < area.right - 1 && box.right > area.left + 1 && box.top < area.bottom - 1 && box.bottom > area.top + 1;
      strip.style.pointerEvents = is_inner ? "none" : "";
    }
    const is_sharing_axis = main_plots.some(
      (other) => other !== plot && (other.xaxis === plot?.xaxis || other.yaxis === plot?.yaxis),
    );
    for (const corner of subplot.querySelectorAll(SOME_GRAPHS_SUBPLOT_CORNERS)) {
      if (corner.onmousedown !== null) {
        corner.style.pointerEvents = is_sharing_axis ? "none" : "";
      }
    }
  }
}

function some_graphs_keep_inner_axis_strips_disabled(graph) {
  if (graph._some_graphs_is_inner_axis_strips_attached) {
    return;
  }
  graph._some_graphs_is_inner_axis_strips_attached = true;
  for (const event of SOME_GRAPHS_RENDER_EVENTS) {
    graph.on(event, () => some_graphs_disable_inner_axis_strips(graph));
  }
  some_graphs_disable_inner_axis_strips(graph);
}

// Whether a Plotly `axis` (of the full layout) is a twin, drawn over another axis with ticks of its own (e.g. a log
// axis over the hidden linear axis which the traces use, see `set_layout_twin_log_axis!`). An axis which also matches
// the axis it overlays (e.g. the names of a heatmap's rows) moves with it by itself, so it is no twin.
function some_graphs_is_twin_axis(axis) {
  return Boolean(axis?.overlaying) && !axis.matches;
}

// Give each twin axis of the `graph` the range of the axis it overlays. Plotly moves both by a drag in the plot area,
// but only the overlaid axis by a drag of its strips.
function some_graphs_follow_twin_axes(graph, plotly) {
  const full = graph._fullLayout;
  if (!full) {
    return;
  }
  const update = {};
  for (const [name, axis] of Object.entries(full)) {
    if (!/^[xy]axis\d*$/.test(name) || !some_graphs_is_twin_axis(axis)) {
      continue;
    }
    // Plotly names the overlaid axis by its id (e.g. `y2` for `yaxis2`).
    const overlaid = full[axis.overlaying.replace(/^([xy])/, "$1axis")];
    if (!overlaid?.range || !axis.range) {
      continue;
    }
    const tolerance = SOME_GRAPHS_SAME_SCALE_TOLERANCE * Math.abs(overlaid.range[1] - overlaid.range[0]);
    if (overlaid.range.some((value, index) => Math.abs(value - axis.range[index]) > tolerance)) {
      update[`${name}.range`] = [...overlaid.range];
    }
  }
  // Plotly's notebook widget doesn't send the change back to Python (as for the axis lines).
  const marked_update = Object.keys(update).length > 0 ? { ...update, _doNotReportToPy: true } : null;
  if (some_graphs_is_change_due(graph, "twin_axes", marked_update)) {
    plotly.relayout(graph, marked_update);
  }
}

function some_graphs_keep_twin_axes(graph, plotly = window.Plotly) {
  if (graph._some_graphs_is_twin_axes_attached) {
    return;
  }
  graph._some_graphs_is_twin_axes_attached = true;
  for (const event of SOME_GRAPHS_RENDER_EVENTS) {
    graph.on(event, () => some_graphs_follow_twin_axes(graph, plotly));
  }
  some_graphs_follow_twin_axes(graph, plotly);
}

// Let the pointer pass through the selections the `graph` draws. Plotly draws a selection's outline over the plot area,
// where it would take the pointer from a zoom, a pan, the wheel or a double click inside the selection. Plotly offers
// no control on the outline (a drag inside it neither moves it nor starts another selection).
function some_graphs_pass_through_selections(graph) {
  if (!graph.querySelectorAll) {
    return;
  }
  for (const path of graph.querySelectorAll(".selectionlayer path")) {
    path.style.pointerEvents = "none";
  }
}

function some_graphs_keep_selections_passing_through(graph) {
  if (graph._some_graphs_is_selections_attached) {
    return;
  }
  graph._some_graphs_is_selections_attached = true;
  for (const event of SOME_GRAPHS_RENDER_EVENTS) {
    graph.on(event, () => some_graphs_pass_through_selections(graph));
  }
  some_graphs_pass_through_selections(graph);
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
// none of them changes anything. A range the user moved (by a zoom or a pan) is kept: a patch of a range applies only
// while the range is the one the figure was built with (as first drawn, or reset to by a double click) or the one it
// was last patched to.
function some_graphs_apply_pixels(graph, plotly) {
  const pixels = graph.layout && graph.layout.meta && graph.layout.meta[SOME_GRAPHS_PIXELS_KEY];
  if (!pixels || !graph._fullLayout || !graph._fullLayout._size) {
    return;
  }
  // Plotly's zoom writes into the range's array, so the ranges are kept as copies.
  if (graph._some_graphs_pixels_layout !== graph.layout) {
    graph._some_graphs_pixels_layout = graph.layout;
    graph._some_graphs_built_ranges = {};
    graph._some_graphs_patched_ranges = {};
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
      const current = layout_value(patch.path);
      if (/^[xy]axis[0-9]*\.range$/.test(patch.path)) {
        graph._some_graphs_built_ranges[patch.path] ??= current?.slice();
        const last = graph._some_graphs_patched_ranges[patch.path];
        if (!is_same(current, graph._some_graphs_built_ranges[patch.path]) && !(last && is_same(current, last))) {
          continue;
        }
        graph._some_graphs_patched_ranges[patch.path] = value.slice();
      }
      is_changed = is_changed || !is_same(current, value);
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
    some_graphs_is_change_due(graph, "pixels", null);
    return;
  }

  // Plotly's `update` gives each trace the value at its place in each field's array, so a trace without a patch of
  // a field gets its current value. Plotly's notebook widget doesn't send the change back to Python (as for hovers).
  const traces = [...values_per_trace.keys()];
  const data_update = { _doNotReportToPy: true };
  for (const path of new Set(traces.flatMap((trace) => Object.keys(values_per_trace.get(trace))))) {
    data_update[path] = traces.map((trace) => values_per_trace.get(trace)[path] ?? graph.data[trace][path]);
  }
  if (some_graphs_is_change_due(graph, "pixels", [data_update, layout_update, traces])) {
    plotly.update(graph, data_update, layout_update, traces);
  }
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

// The key of the layout's `meta` holding what the labels of the points are placed from (see
// `set_layout_point_labels_meta!`).
const SOME_GRAPHS_LABELS_KEY = "some_graphs_labels";

// The placement of the labels of the points is the same as SomeGraphs' (`place_point_labels` and the functions it uses,
// each ported here under its own name with a `some_graphs_` prefix), so both give identical offsets for identical
// inputs. The arithmetic is done in the same order, in the same (64-bit) floating point numbers.
const SOME_GRAPHS_LABEL_ANGLES_COUNT = 24;
const SOME_GRAPHS_LABEL_LINE_LENGTHS = [10, 20, 35, 55, 80, 110];
const SOME_GRAPHS_LABEL_BOX_SHIFTS = [0, 1, -1];
const SOME_GRAPHS_LABEL_JOINT_PLACES_COUNT = 30;
const SOME_GRAPHS_LABEL_OUTSIDE_PIXEL_COST = 2.0;
const SOME_GRAPHS_LABEL_LINE_CROSSING_COST = 100.0;
const SOME_GRAPHS_LABEL_TURN_COST = 0.5;
const SOME_GRAPHS_LABEL_ANY_TURN_COST = 0.1;
const SOME_GRAPHS_LABEL_LENGTH_COST = 1.0;
const SOME_GRAPHS_LABEL_MARKERS_GRID_SIZE = 32;
const SOME_GRAPHS_LABEL_PLACEMENT_MAX_ROUNDS = 20;

// The fixed angles of the directions which are the same for every point.
const SOME_GRAPHS_FIXED_LABEL_ANGLES = {
  AnyDirection: 90.0,
  UpDirection: 90.0,
  UpRightDirection: 45.0,
  RightDirection: 0.0,
  DownRightDirection: -45.0,
  DownDirection: -90.0,
  DownLeftDirection: -135.0,
  LeftDirection: 180.0,
  UpLeftDirection: 135.0,
};

// The screen angle (in degrees, counterclockwise from the right) of a label's `direction` (the name of a
// `LabelDirection`), for a point at `point_x`, `point_y` (in pixels from the top left of the plot area).
function some_graphs_label_direction_angle(direction, point_x, point_y, plot_width, plot_height) {
  if (direction in SOME_GRAPHS_FIXED_LABEL_ANGLES) {
    return SOME_GRAPHS_FIXED_LABEL_ANGLES[direction];
  }

  const point_up = plot_height - point_y;
  const orientation = direction.startsWith("AwayFrom") ? 1.0 : -1.0;
  let delta_x;
  let delta_y;
  if (direction.endsWith("CenterDirection")) {
    delta_x = orientation * (point_x - plot_width / 2);
    delta_y = orientation * (point_up - plot_height / 2);
  } else if (direction.endsWith("RisingDiagonalDirection")) {
    const side = Math.sign(point_up * plot_width - point_x * plot_height);
    delta_x = -orientation * side * plot_height;
    delta_y = orientation * side * plot_width;
  } else if (direction.endsWith("FallingDiagonalDirection")) {
    const side = Math.sign(point_x * plot_height + point_up * plot_width - plot_width * plot_height);
    delta_x = orientation * side * plot_height;
    delta_y = orientation * side * plot_width;
  } else if (direction.endsWith("TopLeftDirection")) {
    delta_x = orientation * point_x;
    delta_y = orientation * (point_up - plot_height);
  } else if (direction.endsWith("TopRightDirection")) {
    delta_x = orientation * (point_x - plot_width);
    delta_y = orientation * (point_up - plot_height);
  } else if (direction.endsWith("BottomLeftDirection")) {
    delta_x = orientation * point_x;
    delta_y = orientation * point_up;
  } else if (direction.endsWith("BottomRightDirection")) {
    delta_x = orientation * (point_x - plot_width);
    delta_y = orientation * point_up;
  } else {
    throw new Error("unknown label direction: " + direction);
  }

  if (delta_x === 0 && delta_y === 0) {
    return 90.0;
  }
  // Adding zero turns a negative zero into a zero, so straight left is 180 rather than -180.
  return (Math.atan2(delta_y + 0.0, delta_x + 0.0) * 180) / Math.PI;
}

// The distance from the center of a box (of `half_width` and `half_height`) to its edge, in a direction (a unit vector).
function some_graphs_box_edge_distance(direction_x, direction_y, half_width, half_height) {
  if (direction_x === 0) {
    return half_height;
  } else if (direction_y === 0) {
    return half_width;
  }
  return Math.min(half_width / Math.abs(direction_x), half_height / Math.abs(direction_y));
}

// Julia's `mod` of a number by a positive `modulus`.
function some_graphs_mod(value, modulus) {
  let remainder = value % modulus;
  if (remainder !== 0 && remainder < 0) {
    remainder += modulus;
  }
  return remainder;
}

// The candidate places of each label, in flat arrays indexed by `label_index * n_candidates + candidate_index`.
function some_graphs_label_candidates(inputs) {
  const n_labels = inputs.x_per_label.length;
  const n_candidates =
    SOME_GRAPHS_LABEL_ANGLES_COUNT * SOME_GRAPHS_LABEL_LINE_LENGTHS.length * SOME_GRAPHS_LABEL_BOX_SHIFTS.length;
  const angle_step = 360 / SOME_GRAPHS_LABEL_ANGLES_COUNT;
  const shortest_line_length = Math.min(...SOME_GRAPHS_LABEL_LINE_LENGTHS);
  const size = n_candidates * n_labels;
  const candidates = {
    n_candidates,
    n_labels,
    ax: new Int32Array(size),
    ay: new Int32Array(size),
    left: new Float64Array(size),
    top: new Float64Array(size),
    right: new Float64Array(size),
    bottom: new Float64Array(size),
    line_start_x: new Float64Array(size),
    line_start_y: new Float64Array(size),
    line_end_x: new Float64Array(size),
    line_end_y: new Float64Array(size),
    cost: new Float64Array(size),
    is_clear: new Array(size).fill(true),
  };

  for (let label_index = 0; label_index < n_labels; label_index += 1) {
    const point_x = inputs.x_per_label[label_index];
    const point_y = inputs.y_per_label[label_index];
    const half_width = inputs.width_per_label[label_index] / 2;
    const half_height = inputs.height_per_label[label_index] / 2;
    const standoff = inputs.standoff_per_label[label_index];
    const angle = inputs.angle_per_label[label_index];
    const turn_cost = inputs.turn_cost_per_label[label_index];

    let candidate_index = 0;
    for (let turn_index = 1; turn_index <= SOME_GRAPHS_LABEL_ANGLES_COUNT; turn_index += 1) {
      // The steps from the direction are 0, -1, 1, -2, 2, ...
      let turn_steps = Math.floor(turn_index / 2);
      if (turn_index % 2 === 0) {
        turn_steps = -turn_steps;
      }
      const radians = ((angle + turn_steps * angle_step) * Math.PI) / 180;
      const direction_x = Math.cos(radians);
      const direction_y = -Math.sin(radians);
      // The box may slide sideways (across the direction), as far as its own extent across it.
      const across_x = -direction_y;
      const across_y = direction_x;
      const across_extent = half_width * Math.abs(across_x) + half_height * Math.abs(across_y);

      for (const line_length of SOME_GRAPHS_LABEL_LINE_LENGTHS) {
        for (const box_shift of SOME_GRAPHS_LABEL_BOX_SHIFTS) {
          const position = label_index * n_candidates + candidate_index;
          candidate_index += 1;
          const center_distance =
            standoff + line_length + some_graphs_box_edge_distance(direction_x, direction_y, half_width, half_height);
          const ax = Math.round(center_distance * direction_x + box_shift * across_extent * across_x);
          const ay = Math.round(center_distance * direction_y + box_shift * across_extent * across_y);
          const center_x = point_x + ax;
          const center_y = point_y + ay;

          // Plotly draws the line from the point towards the box's center, up to the box's edge.
          const offset_length = Math.sqrt(ax * ax + ay * ay);
          const line_direction_x = ax / offset_length;
          const line_direction_y = ay / offset_length;
          const edge_distance = some_graphs_box_edge_distance(
            line_direction_x,
            line_direction_y,
            half_width,
            half_height,
          );

          candidates.ax[position] = ax;
          candidates.ay[position] = ay;
          candidates.left[position] = center_x - half_width;
          candidates.top[position] = center_y - half_height;
          candidates.right[position] = center_x + half_width;
          candidates.bottom[position] = center_y + half_height;
          candidates.line_start_x[position] = point_x + standoff * line_direction_x;
          candidates.line_start_y[position] = point_y + standoff * line_direction_y;
          candidates.line_end_x[position] = center_x - edge_distance * line_direction_x;
          candidates.line_end_y[position] = center_y - edge_distance * line_direction_y;
          // The turn is of the line (towards the box's center), which a sideways box bends away from the ray.
          const line_angle = (Math.atan2(-ay, ax) * 180) / Math.PI;
          const turn = Math.abs(some_graphs_mod(line_angle - angle + 180, 360) - 180);
          candidates.cost[position] =
            turn * turn_cost + (line_length - shortest_line_length) * SOME_GRAPHS_LABEL_LENGTH_COST;
        }
      }
    }
  }

  return candidates;
}

// The area (in square pixels) where two boxes overlap, 0 if they don't (touching doesn't count).
function some_graphs_overlap_area(
  first_left,
  first_top,
  first_right,
  first_bottom,
  second_left,
  second_top,
  second_right,
  second_bottom,
) {
  const overlap_width = Math.min(first_right, second_right) - Math.max(first_left, second_left);
  const overlap_height = Math.min(first_bottom, second_bottom) - Math.max(first_top, second_top);
  if (overlap_width > 0 && overlap_height > 0) {
    return overlap_width * overlap_height;
  }
  return 0.0;
}

// Whether a segment passes over a circle (touching doesn't count).
function some_graphs_is_segment_over_circle(start_x, start_y, end_x, end_y, center_x, center_y, radius) {
  const delta_x = end_x - start_x;
  const delta_y = end_y - start_y;
  const squared_length = delta_x * delta_x + delta_y * delta_y;
  let fraction;
  if (squared_length === 0) {
    fraction = 0.0;
  } else {
    fraction = Math.min(
      Math.max(((center_x - start_x) * delta_x + (center_y - start_y) * delta_y) / squared_length, 0),
      1,
    );
  }
  const nearest_x = start_x + fraction * delta_x;
  const nearest_y = start_y + fraction * delta_y;
  return (
    (nearest_x - center_x) * (nearest_x - center_x) + (nearest_y - center_y) * (nearest_y - center_y) <
    radius * radius
  );
}

// Add to the cost of each candidate place of each label the penalties which don't depend on the other labels. A
// label's own marker (whose center is at its point, to a thousandth of a pixel) doesn't count.
function some_graphs_add_labels_static_costs(candidates, inputs) {
  const n_markers = inputs.x_per_marker.length;

  // The indices of the markers whose centers are in each grid cell.
  const markers_per_cell = new Map();
  for (let marker_index = 0; marker_index < n_markers; marker_index += 1) {
    const cell =
      Math.floor(inputs.x_per_marker[marker_index] / SOME_GRAPHS_LABEL_MARKERS_GRID_SIZE) +
      "," +
      Math.floor(inputs.y_per_marker[marker_index] / SOME_GRAPHS_LABEL_MARKERS_GRID_SIZE);
    if (!markers_per_cell.has(cell)) {
      markers_per_cell.set(cell, []);
    }
    markers_per_cell.get(cell).push(marker_index);
  }
  const largest_radius = n_markers === 0 ? 0.0 : Math.max(...inputs.radius_per_marker);
  const grid_size = SOME_GRAPHS_LABEL_MARKERS_GRID_SIZE;

  const { n_candidates, n_labels } = candidates;
  for (let label_index = 0; label_index < n_labels; label_index += 1) {
    for (let candidate_index = 0; candidate_index < n_candidates; candidate_index += 1) {
      const position = label_index * n_candidates + candidate_index;
      const left = candidates.left[position];
      const top = candidates.top[position];
      const right = candidates.right[position];
      const bottom = candidates.bottom[position];
      const line_start_x = candidates.line_start_x[position];
      const line_start_y = candidates.line_start_y[position];
      const line_end_x = candidates.line_end_x[position];
      const line_end_y = candidates.line_end_y[position];

      const box_area = (right - left) * (bottom - top);
      let cost =
        SOME_GRAPHS_LABEL_OUTSIDE_PIXEL_COST *
        (box_area - some_graphs_overlap_area(left, top, right, bottom, 0, 0, inputs.plot_width, inputs.plot_height));

      // The line ends at the box, so one search covers both.
      const first_cell_x = Math.floor((Math.min(left, line_start_x) - largest_radius) / grid_size);
      const last_cell_x = Math.floor((Math.max(right, line_start_x) + largest_radius) / grid_size);
      const first_cell_y = Math.floor((Math.min(top, line_start_y) - largest_radius) / grid_size);
      const last_cell_y = Math.floor((Math.max(bottom, line_start_y) + largest_radius) / grid_size);
      for (let cell_x = first_cell_x; cell_x <= last_cell_x; cell_x += 1) {
        for (let cell_y = first_cell_y; cell_y <= last_cell_y; cell_y += 1) {
          for (const marker_index of markers_per_cell.get(cell_x + "," + cell_y) || []) {
            const marker_x = inputs.x_per_marker[marker_index];
            const marker_y = inputs.y_per_marker[marker_index];
            if (
              Math.abs(marker_x - inputs.x_per_label[label_index]) < 1e-3 &&
              Math.abs(marker_y - inputs.y_per_label[label_index]) < 1e-3
            ) {
              continue;
            }
            const radius = inputs.radius_per_marker[marker_index];
            cost +=
              (some_graphs_overlap_area(
                left,
                top,
                right,
                bottom,
                marker_x - radius,
                marker_y - radius,
                marker_x + radius,
                marker_y + radius,
              ) *
                Math.PI) /
              4;
            if (
              some_graphs_is_segment_over_circle(
                line_start_x,
                line_start_y,
                line_end_x,
                line_end_y,
                marker_x,
                marker_y,
                radius,
              )
            ) {
              cost += SOME_GRAPHS_LABEL_LINE_CROSSING_COST;
            }
          }
        }
      }

      candidates.cost[position] += cost;
      candidates.is_clear[position] = cost === 0;
    }
  }
}

// The sign of the turn from the segment from (`start_x`, `start_y`) to (`end_x`, `end_y`) towards a point.
function some_graphs_turn_sign(start_x, start_y, end_x, end_y, point_x, point_y) {
  return Math.sign((end_x - start_x) * (point_y - start_y) - (end_y - start_y) * (point_x - start_x));
}

// Whether the lines of two labels in their places (positions in the candidates' arrays) cross.
function some_graphs_do_lines_cross(candidates, first_position, second_position) {
  const first_start_x = candidates.line_start_x[first_position];
  const first_start_y = candidates.line_start_y[first_position];
  const first_end_x = candidates.line_end_x[first_position];
  const first_end_y = candidates.line_end_y[first_position];
  const second_start_x = candidates.line_start_x[second_position];
  const second_start_y = candidates.line_start_y[second_position];
  const second_end_x = candidates.line_end_x[second_position];
  const second_end_y = candidates.line_end_y[second_position];
  const first_turns =
    some_graphs_turn_sign(first_start_x, first_start_y, first_end_x, first_end_y, second_start_x, second_start_y) *
    some_graphs_turn_sign(first_start_x, first_start_y, first_end_x, first_end_y, second_end_x, second_end_y);
  const second_turns =
    some_graphs_turn_sign(second_start_x, second_start_y, second_end_x, second_end_y, first_start_x, first_start_y) *
    some_graphs_turn_sign(second_start_x, second_start_y, second_end_x, second_end_y, first_end_x, first_end_y);
  return first_turns < 0 && second_turns < 0;
}

// Whether the line of one label in its place passes through the box of another label in its place.
function some_graphs_does_line_cross_box(candidates, line_position, box_position) {
  const start_x = candidates.line_start_x[line_position];
  const start_y = candidates.line_start_y[line_position];
  const delta_x = candidates.line_end_x[line_position] - start_x;
  const delta_y = candidates.line_end_y[line_position] - start_y;
  const left = candidates.left[box_position];
  const top = candidates.top[box_position];
  const right = candidates.right[box_position];
  const bottom = candidates.bottom[box_position];

  // Clip the line to the box (Liang-Barsky). The part inside the box is from `low_fraction` to `high_fraction`.
  let low_fraction = 0.0;
  let high_fraction = 1.0;
  for (const [delta, distance] of [
    [-delta_x, start_x - left],
    [delta_x, right - start_x],
    [-delta_y, start_y - top],
    [delta_y, bottom - start_y],
  ]) {
    if (delta === 0) {
      if (distance <= 0) {
        return false;
      }
    } else if (delta < 0) {
      low_fraction = Math.max(low_fraction, distance / delta);
    } else {
      high_fraction = Math.min(high_fraction, distance / delta);
    }
  }
  return low_fraction < high_fraction;
}

// The cost of two labels in their places.
function some_graphs_labels_pair_cost(
  candidates,
  first_place_index,
  first_label_index,
  second_place_index,
  second_label_index,
) {
  const first_position = first_label_index * candidates.n_candidates + first_place_index;
  const second_position = second_label_index * candidates.n_candidates + second_place_index;
  let cost = some_graphs_overlap_area(
    candidates.left[first_position],
    candidates.top[first_position],
    candidates.right[first_position],
    candidates.bottom[first_position],
    candidates.left[second_position],
    candidates.top[second_position],
    candidates.right[second_position],
    candidates.bottom[second_position],
  );
  if (some_graphs_do_lines_cross(candidates, first_position, second_position)) {
    cost += SOME_GRAPHS_LABEL_LINE_CROSSING_COST;
  }
  if (some_graphs_does_line_cross_box(candidates, first_position, second_position)) {
    cost += SOME_GRAPHS_LABEL_LINE_CROSSING_COST;
  }
  if (some_graphs_does_line_cross_box(candidates, second_position, first_position)) {
    cost += SOME_GRAPHS_LABEL_LINE_CROSSING_COST;
  }
  return cost;
}

// The cost of a label in a place, given the places of the other labels (ignoring those not placed yet, at -1).
function some_graphs_label_place_cost(candidates, place_per_label, label_index, place_index) {
  let cost = candidates.cost[label_index * candidates.n_candidates + place_index];
  place_per_label.forEach((other_place_index, other_label_index) => {
    if (other_label_index !== label_index && other_place_index >= 0) {
      cost += some_graphs_labels_pair_cost(candidates, place_index, label_index, other_place_index, other_label_index);
    }
  });
  return cost;
}

// The cheapest place of a label, given the places of the other labels, and its cost.
function some_graphs_cheapest_label_place(candidates, place_per_label, label_index) {
  let best_place_index = -1;
  let best_cost = Infinity;
  for (let place_index = 0; place_index < candidates.n_candidates; place_index += 1) {
    const cost = some_graphs_label_place_cost(candidates, place_per_label, label_index, place_index);
    if (cost < best_cost) {
      best_place_index = place_index;
      best_cost = cost;
    }
  }
  return [best_place_index, best_cost];
}

// Whether two labels interact: they cost each other something in their current places, or one is in the way of one of
// the other's cheapest places.
function some_graphs_do_labels_interact(
  candidates,
  place_per_label,
  joint_places_per_label,
  first_label_index,
  second_label_index,
) {
  const first_place_index = place_per_label[first_label_index];
  const second_place_index = place_per_label[second_label_index];
  const pair_cost = (first_place, second_place) =>
    some_graphs_labels_pair_cost(candidates, first_place, first_label_index, second_place, second_label_index);
  if (pair_cost(first_place_index, second_place_index) > 0) {
    return true;
  }
  for (const place_index of joint_places_per_label[first_label_index]) {
    if (pair_cost(place_index, second_place_index) > 0) {
      return true;
    }
  }
  for (const place_index of joint_places_per_label[second_label_index]) {
    if (pair_cost(first_place_index, place_index) > 0) {
      return true;
    }
  }
  return false;
}

// Move two labels together to their cheapest pair of places, if it is cheaper than their current places. Return
// whether they moved.
function some_graphs_move_labels_together(
  candidates,
  place_per_label,
  joint_places_per_label,
  first_label_index,
  second_label_index,
) {
  const current_first_place_index = place_per_label[first_label_index];
  const current_second_place_index = place_per_label[second_label_index];
  const first_places = [current_first_place_index, ...joint_places_per_label[first_label_index]];
  const second_places = [current_second_place_index, ...joint_places_per_label[second_label_index]];

  // The cost of each tried place of each of the two labels, without the cost of the pair itself.
  const first_cost_per_place = first_places.map(
    (place_index) =>
      some_graphs_label_place_cost(candidates, place_per_label, first_label_index, place_index) -
      some_graphs_labels_pair_cost(
        candidates,
        place_index,
        first_label_index,
        current_second_place_index,
        second_label_index,
      ),
  );
  const second_cost_per_place = second_places.map(
    (place_index) =>
      some_graphs_label_place_cost(candidates, place_per_label, second_label_index, place_index) -
      some_graphs_labels_pair_cost(
        candidates,
        place_index,
        second_label_index,
        current_first_place_index,
        first_label_index,
      ),
  );

  // The current places come first, so they win ties.
  let best_first_place_index = current_first_place_index;
  let best_second_place_index = current_second_place_index;
  let best_cost = Infinity;
  first_places.forEach((first_place_index, first_position) => {
    second_places.forEach((second_place_index, second_position) => {
      const cost =
        first_cost_per_place[first_position] +
        second_cost_per_place[second_position] +
        some_graphs_labels_pair_cost(
          candidates,
          first_place_index,
          first_label_index,
          second_place_index,
          second_label_index,
        );
      if (cost < best_cost) {
        best_cost = cost;
        best_first_place_index = first_place_index;
        best_second_place_index = second_place_index;
      }
    });
  });

  place_per_label[first_label_index] = best_first_place_index;
  place_per_label[second_label_index] = best_second_place_index;
  return best_first_place_index !== current_first_place_index || best_second_place_index !== current_second_place_index;
}

// The indices of the `values`, sorted by their values, ties keeping the indices' order (as Julia's `sortperm`).
function some_graphs_sort_permutation(values) {
  return Array.from(values.keys()).sort((first, second) => values[first] - values[second] || first - second);
}

// The offset (`ax`, `ay`, in pixels) of each label's center from its point (see `place_point_labels`). The `inputs`
// hold the same keywords.
function some_graphs_place_point_labels(inputs) {
  const candidates = some_graphs_label_candidates(inputs);
  some_graphs_add_labels_static_costs(candidates, inputs);
  const { n_candidates, n_labels } = candidates;

  // The index of the place of each label, or -1 if it isn't placed yet.
  const place_per_label = new Array(n_labels).fill(-1);

  // The cheapest places of each label by its own costs, which a joint move of two labels tries.
  const n_joint_places = Math.min(SOME_GRAPHS_LABEL_JOINT_PLACES_COUNT, n_candidates);
  const joint_places_per_label = [];
  for (let label_index = 0; label_index < n_labels; label_index += 1) {
    const costs = Array.from(candidates.cost.slice(label_index * n_candidates, (label_index + 1) * n_candidates));
    joint_places_per_label.push(some_graphs_sort_permutation(costs).slice(0, n_joint_places));
  }

  const n_clear_places_per_label = [];
  for (let label_index = 0; label_index < n_labels; label_index += 1) {
    let n_clear_places = 0;
    for (let place_index = 0; place_index < n_candidates; place_index += 1) {
      if (candidates.is_clear[label_index * n_candidates + place_index]) {
        n_clear_places += 1;
      }
    }
    n_clear_places_per_label.push(n_clear_places);
  }
  for (const label_index of some_graphs_sort_permutation(n_clear_places_per_label)) {
    place_per_label[label_index] = some_graphs_cheapest_label_place(candidates, place_per_label, label_index)[0];
  }

  for (let round = 0; round < SOME_GRAPHS_LABEL_PLACEMENT_MAX_ROUNDS; round += 1) {
    let did_move = false;

    for (let label_index = 0; label_index < n_labels; label_index += 1) {
      const current_cost = some_graphs_label_place_cost(
        candidates,
        place_per_label,
        label_index,
        place_per_label[label_index],
      );
      const [place_index, place_cost] = some_graphs_cheapest_label_place(candidates, place_per_label, label_index);
      if (place_cost < current_cost) {
        place_per_label[label_index] = place_index;
        did_move = true;
      }
    }

    for (let first_label_index = 0; first_label_index < n_labels; first_label_index += 1) {
      for (let second_label_index = first_label_index + 1; second_label_index < n_labels; second_label_index += 1) {
        const are_interacting = some_graphs_do_labels_interact(
          candidates,
          place_per_label,
          joint_places_per_label,
          first_label_index,
          second_label_index,
        );
        if (
          are_interacting &&
          some_graphs_move_labels_together(
            candidates,
            place_per_label,
            joint_places_per_label,
            first_label_index,
            second_label_index,
          )
        ) {
          did_move = true;
        }
      }
    }

    if (!did_move) {
      break;
    }
  }

  const ax_per_label = [];
  const ay_per_label = [];
  place_per_label.forEach((place_index, label_index) => {
    ax_per_label.push(candidates.ax[label_index * n_candidates + place_index]);
    ay_per_label.push(candidates.ay[label_index * n_candidates + place_index]);
  });
  return [ax_per_label, ay_per_label];
}

// Place the labels of the points of the `graph` again, for its plot area as Plotly draws it now (its ranges and domains,
// which Plotly may have widened or narrowed), and move their annotations only if any offset changed. The placement is
// skipped if neither the figure nor its data area changed since the last one. Show each label only while its point's
// trace is shown (a legend click hides a trace). Hiding a label doesn't move the others.
function some_graphs_place_labels(graph, plotly) {
  const meta = graph.layout && graph.layout.meta && graph.layout.meta[SOME_GRAPHS_LABELS_KEY];
  const full_layout = graph._fullLayout;
  if (!meta || !full_layout || !full_layout.xaxis || !full_layout.yaxis) {
    return;
  }
  const x_axis = full_layout.xaxis;
  const y_axis = full_layout.yaxis;
  const annotations = graph.layout.annotations || [];
  const update = {};

  // The placement depends only on the `meta` and on the data area (the axes' lengths and ranges), so a render which
  // changes none of these (e.g. a legend click) places nothing again.
  const data_area = [x_axis._length, y_axis._length, ...x_axis.range, ...y_axis.range].join(",");
  if (graph._some_graphs_placed_labels_meta !== meta || graph._some_graphs_placed_labels_data_area !== data_area) {
    graph._some_graphs_placed_labels_meta = meta;
    graph._some_graphs_placed_labels_data_area = data_area;
    const plot_width = x_axis._length;
    const plot_height = y_axis._length;
    const x_per_label = meta.x_per_label.map((value) => x_axis.l2p(value));
    const y_per_label = meta.y_per_label.map((value) => y_axis.l2p(value));
    const inputs = {
      x_per_label,
      y_per_label,
      angle_per_label: meta.direction_per_label.map((direction, label_index) =>
        some_graphs_label_direction_angle(
          direction,
          x_per_label[label_index],
          y_per_label[label_index],
          plot_width,
          plot_height,
        ),
      ),
      turn_cost_per_label: meta.direction_per_label.map((direction) =>
        direction === "AnyDirection" ? SOME_GRAPHS_LABEL_ANY_TURN_COST : SOME_GRAPHS_LABEL_TURN_COST,
      ),
      width_per_label: meta.width_per_label,
      height_per_label: meta.height_per_label,
      standoff_per_label: meta.standoff_per_label,
      x_per_marker: meta.x_per_marker.map((value) => x_axis.l2p(value)),
      y_per_marker: meta.y_per_marker.map((value) => y_axis.l2p(value)),
      radius_per_marker: meta.radius_per_marker,
      plot_width,
      plot_height,
    };
    const [ax_per_label, ay_per_label] = some_graphs_place_point_labels(inputs);
    ax_per_label.forEach((ax, label_index) => {
      const ay = ay_per_label[label_index];
      const annotation_index = meta.first_annotation + label_index;
      const annotation = annotations[annotation_index] || {};
      if (meta.has_line) {
        if (annotation.ax !== ax || annotation.ay !== ay) {
          update["annotations[" + annotation_index + "].ax"] = ax;
          update["annotations[" + annotation_index + "].ay"] = ay;
        }
      } else if (annotation.xshift !== ax || annotation.yshift !== -ay) {
        update["annotations[" + annotation_index + "].xshift"] = ax;
        update["annotations[" + annotation_index + "].yshift"] = -ay;
      }
    });
  }

  if (meta.trace_per_label) {
    meta.trace_per_label.forEach((trace_index, label_index) => {
      const annotation_index = meta.first_annotation + label_index;
      const annotation = annotations[annotation_index] || {};
      const trace = graph.data[trace_index] || {};
      const is_visible = trace.visible !== "legendonly" && trace.visible !== false;
      if ((annotation.visible ?? true) !== is_visible) {
        update["annotations[" + annotation_index + "].visible"] = is_visible;
      }
    });
  }

  // Plotly's notebook widget doesn't send the change back to Python (as for hovers).
  const marked_update = Object.keys(update).length > 0 ? { ...update, _doNotReportToPy: true } : null;
  if (some_graphs_is_change_due(graph, "point_labels", marked_update)) {
    plotly.relayout(graph, marked_update);
  }
}

function some_graphs_keep_point_labels(graph, plotly = window.Plotly) {
  if (graph._some_graphs_is_keeping_point_labels) {
    return;
  }
  graph._some_graphs_is_keeping_point_labels = true;
  for (const event of SOME_GRAPHS_RENDER_EVENTS) {
    graph.on(event, () => some_graphs_place_labels(graph, plotly));
  }
  some_graphs_place_labels(graph, plotly);
}

// Forget what the hooks keep on a `graph` element: whether each is attached, and what each last did.
function some_graphs_forget(graph) {
  for (const key of Object.keys(graph)) {
    if (key.startsWith("_some_graphs_")) {
      delete graph[key];
    }
  }
}

function some_graphs_attach(graph, plotly = window.Plotly) {
  // A purged graph has no `on`. Drawn anew, it has another `on`, without the hooks' listeners.
  if (!graph.on) {
    return;
  }
  if (graph._some_graphs_attached_on !== graph.on) {
    some_graphs_forget(graph);
    graph._some_graphs_attached_on = graph.on;
  }
  some_graphs_keep_pixels(graph, plotly);
  some_graphs_fit_same_scale(graph, plotly);
  some_graphs_keep_axis_lines(graph, plotly);
  some_graphs_keep_inner_axis_strips_disabled(graph);
  some_graphs_keep_twin_axes(graph, plotly);
  some_graphs_keep_selections_passing_through(graph);
  some_graphs_build_hovers(graph, plotly);
  some_graphs_keep_point_labels(graph, plotly);
}
