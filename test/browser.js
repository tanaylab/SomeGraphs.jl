// The browser smoke tier of SomeGraphs' browser script (see `browser.jl`). Usage:
//
//     node browser.js <playwright-core directory> <plotly.js file> <page>...
//
// Load each SomeGraphs page in a headless Chromium (with the local plotly.js), play each family of gestures on a fresh
// load of it, and print one JSON line per page and gesture: whether the gesture `took_effect` on the ranges (or the
// size, the shown traces, the selection) of the graph's main axes (those of its first trace), whether this `held` a
// second later, whether a reset (`is_reset`) brought back the ranges the page showed once loaded (`did_reset`), how
// many `renders` Plotly made meanwhile, and any page `errors`. If the browser can't be launched, print one line with
// its `launch_error` instead.

const path = require("path");

const [playwright_directory, plotly_path, ...page_paths] = process.argv.slice(2);
const { chromium } = require(path.join(playwright_directory, "node_modules", "playwright-core"));

// How long to wait for Plotly to settle after a gesture (in milliseconds), and how long a change must then hold.
const SETTLE_MILLISECONDS = 500;
const HOLD_MILLISECONDS = 1000;

// The state of the page's graph the gestures change: the ranges of its main axes, which of its traces are shown, the
// size of its plot area, its selections, and the number of renders so far.
const STATE = () => {
  const graph = document.querySelector(".js-plotly-plot");
  const trace = graph.data[0];
  const axes = [(trace.xaxis || "x").replace(/^x/, "xaxis"), (trace.yaxis || "y").replace(/^y/, "yaxis")];
  const rounded = (range) => range.map((value) => +value.toPrecision(9));
  return {
    ranges: Object.fromEntries(axes.map((axis) => [axis, rounded(graph._fullLayout[axis].range)])),
    visible: graph.data.map((each) => (each.visible === undefined ? true : each.visible)),
    size: [graph._fullLayout._size.w, graph._fullLayout._size.h],
    selections: JSON.stringify(graph.layout.selections || []),
    renders: window.some_graphs_renders,
  };
};

async function load(browser, page_path) {
  const page = await browser.newPage({ viewport: { width: 1100, height: 850 } });
  const errors = [];
  page.on("pageerror", (error) => errors.push(String(error)));
  const script = "text/javascript";
  await page.route("https://cdn.plot.ly/**", (route) => route.fulfill({ path: plotly_path, contentType: script }));
  await page.route("https://cdnjs.cloudflare.com/**", (route) => route.fulfill({ body: "", contentType: script }));
  await page.goto("file://" + path.resolve(page_path));
  const is_drawn = () => document.querySelector(".js-plotly-plot")?._fullLayout?._size;
  await page.waitForFunction(is_drawn, null, { timeout: 30000 });
  await page.evaluate(() => {
    window.some_graphs_renders = 0;
    document.querySelector(".js-plotly-plot").on("plotly_afterplot", () => {
      window.some_graphs_renders += 1;
    });
  });
  await page.waitForTimeout(SETTLE_MILLISECONDS);
  // A drag strip Plotly made inert (of a fixed axis) must not take the pointer.
  const n_active_inert_strips = await page.evaluate(() => [...document.querySelectorAll(".draglayer .drag")]
    .filter((strip) => strip.onmousedown === null && getComputedStyle(strip).pointerEvents !== "none").length);
  if (n_active_inert_strips > 0) {
    errors.push(n_active_inert_strips + " inert drag strips take the pointer");
  }
  // An active drag handle of one subplot must not lie over one of another subplot, or it would take its drags.
  const overlaps = await page.evaluate(() => {
    const name = (node) => node.parentNode.getAttribute("class") + " " + node.getAttribute("class").split(" ")[0];
    const actives = [...document.querySelectorAll(".draglayer .drag")]
      .filter((node) => getComputedStyle(node).pointerEvents !== "none")
      .map((node) => ({ node, box: node.getBoundingClientRect() }));
    const overlaps = [];
    for (const [index, first] of actives.entries()) {
      for (const second of actives.slice(index + 1)) {
        const width = Math.min(first.box.right, second.box.right) - Math.max(first.box.left, second.box.left);
        const height = Math.min(first.box.bottom, second.box.bottom) - Math.max(first.box.top, second.box.top);
        if (first.node.parentNode !== second.node.parentNode && width > 1 && height > 1) {
          overlaps.push(name(first.node) + " / " + name(second.node));
        }
      }
    }
    return overlaps;
  });
  if (overlaps.length > 0) {
    errors.push("drag handles of different subplots overlap: " + overlaps.join(", "));
  }
  const handles = await page.locator(".draglayer .nsewdrag").all();
  const boxes = (await Promise.all(handles.map((handle) => handle.boundingBox()))).filter((box) => box);
  const area = boxes.sort((left, right) => right.width * right.height - left.width * left.height)[0];
  const at = (x, y) => [area.x + area.width * x, area.y + area.height * y];
  return { page, errors, at };
}

async function drag(page, at, from, to) {
  await page.mouse.move(...at(...from));
  await page.mouse.down();
  await page.mouse.move(...at(...to), { steps: 8 });
  await page.mouse.up();
}

// Click a button of the modebar, if the graph has it (e.g. no "select" for distributions, which can't be selected).
// Return whether it did.
async function click_modebar(page, at, attribute, value) {
  await page.mouse.move(...at(0.5, 0.5));
  const button = page.locator(`.modebar-btn[data-attr='${attribute}'][data-val='${value}']`);
  if ((await button.count()) === 0) {
    return false;
  }
  await button.first().click();
  return true;
}

// Zoom into the middle of the plot by dragging a box.
async function box_zoom({ page, at }) {
  await drag(page, at, [0.3, 0.3], [0.6, 0.6]);
}

// Each gesture plays on a loaded page, after its `prepare` step (if any), and returns `false` if the page doesn't have
// it. Its `part` is the part of the state it changes. A reset (`is_reset`) returns the ranges to those of the loaded
// page.
const GESTURES = {
  box_zoom: { part: "ranges", play: box_zoom },
  wheel: {
    part: "ranges",
    play: async ({ page, at }) => {
      await page.mouse.move(...at(0.5, 0.5));
      await page.mouse.wheel(0, -200);
    },
  },
  pan: {
    part: "ranges",
    play: async ({ page, at }) => {
      if (!(await click_modebar(page, at, "dragmode", "pan"))) {
        return false;
      }
      await drag(page, at, [0.5, 0.5], [0.6, 0.4]);
    },
  },
  double_click: {
    part: "ranges",
    is_reset: true,
    prepare: box_zoom,
    play: async ({ page, at }) => page.mouse.dblclick(...at(0.5, 0.5)),
  },
  reset_axes: {
    part: "ranges",
    is_reset: true,
    prepare: box_zoom,
    play: async ({ page, at }) => click_modebar(page, at, "zoom", "reset"),
  },
  autoscale: {
    part: "ranges",
    prepare: box_zoom,
    play: async ({ page, at }) => click_modebar(page, at, "zoom", "auto"),
  },
  // Only a figure whose size isn't given follows the window.
  resize: {
    part: "size",
    play: async ({ page }) => {
      if (await page.evaluate(() => document.querySelector(".js-plotly-plot").layout.width !== undefined)) {
        return false;
      }
      await page.setViewportSize({ width: 800, height: 650 });
    },
  },
  // Only an entry of a data legend takes clicks (a legend of symbols, e.g. of sizes, has `itemclick` false).
  legend_click: {
    part: "visible",
    play: async ({ page }) => {
      const index = await page.evaluate(() => {
        const graph = document.querySelector(".js-plotly-plot");
        return [...document.querySelectorAll("g.traces")].findIndex((item) => {
          const legend = item.__data__?.[0]?.trace?.legend || "legend";
          return graph._fullLayout[legend]?.itemclick !== false;
        });
      });
      if (index < 0) {
        return false;
      }
      const box = await page.locator("g.traces").nth(index).boundingBox();
      await page.mouse.click(box.x + 20, box.y + box.height / 2);
    },
  },
  // The drag starts in the middle of the plot, inside any selection the page draws there.
  box_select: {
    part: "selections",
    play: async ({ page, at }) => {
      if (!(await click_modebar(page, at, "dragmode", "select"))) {
        return false;
      }
      await drag(page, at, [0.4, 0.4], [0.8, 0.8]);
    },
  },
};

(async () => {
  let browser = null;
  try {
    browser = await chromium.launch();
  } catch (error) {
    console.log(JSON.stringify({ launch_error: String(error) }));
    return;
  }
  for (const page_path of page_paths) {
    for (const [name, gesture] of Object.entries(GESTURES)) {
      const loaded = await load(browser, page_path);
      const loaded_state = await loaded.page.evaluate(STATE);
      let before_state = loaded_state;
      if (gesture.prepare) {
        await gesture.prepare(loaded);
        await loaded.page.waitForTimeout(SETTLE_MILLISECONDS);
        before_state = await loaded.page.evaluate(STATE);
      }
      const is_played = (await gesture.play(loaded)) !== false;
      if (is_played) {
        await loaded.page.waitForTimeout(SETTLE_MILLISECONDS);
        const played_state = await loaded.page.evaluate(STATE);
        await loaded.page.waitForTimeout(HOLD_MILLISECONDS);
        const held_state = await loaded.page.evaluate(STATE);
        const part = (state) => JSON.stringify(state[gesture.part]);
        console.log(JSON.stringify({
          page: path.basename(page_path),
          gesture: name,
          took_effect: part(played_state) !== part(before_state),
          held: part(held_state) === part(played_state),
          is_reset: gesture.is_reset === true,
          did_reset: gesture.is_reset ? part(played_state) === part(loaded_state) : null,
          renders: held_state.renders - before_state.renders,
          errors: loaded.errors,
        }));
      }
      await loaded.page.close();
    }
  }
  await browser.close();
})();
